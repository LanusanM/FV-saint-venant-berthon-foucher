program main

    use parametres
    use cas_test
    use VF
    use VF_2D
    use sortie
    use solution_exacte
    use flux
    implicit none

    integer :: Nx, Ny, dim, cas, schema
    real(pr) :: xmin, xmax, ymin, ymax, Tmax, CFL, hG, hD, xb, z0, q_in, h_out


    integer :: i, j
    real(pr) :: dx, dy
    real(pr), dimension(:), allocatable :: x, y, z
    real(pr), dimension(:,:), allocatable :: w, w_ex, z2
    real(pr), dimension(:,:,:), allocatable :: w2

    call read_param("donnees.dat" ,dim, Nx, Ny, xmin, xmax, ymin, ymax, xb, Tmax, CFL, cas, hG, hD, z0, schema)


    select case (dim)
    case(1)
        dx = (xmax-xmin)/Nx
        allocate(x(0:Nx+1), z(0:Nx+1), w(dim + 1, 0:Nx+1), w_ex(dim + 1,0:Nx+1))

        do i = 0, Nx+1
            x(i) = xmin + (i-0.5_pr)*dx
        end do

        select case (cas)
        case (1)
            call init_rupture_barrage(Nx, x, xb, hG, hD, w, z, z0)
        case (2)
            call init_lac_repos(Nx, x, z0, w, z)
        case default
            print *, "Cas-test inconnu :", cas
            stop
        end select



        select case (schema)
        case (1)
            call resolution_1D(Nx, w, dx, CFL, Tmax)
        case (2)
            call resolution_1D_BF(Nx, w, z, dx, CFL, Tmax, cas, q_in, h_out)
        case default
            print *, "Schema inconnu :", schema
            stop
        end select

        call ecrire_resultats(Nx, x, w, z, "resultats/final.dat")


        select case (cas)
        case (1)
            call solution_exacte_barrage(Nx, x, Tmax, xb, hG, hD, w_ex)
            call ecrire_resultats(Nx, x, w_ex, z, "resultats/exacte.dat")
            print *, "Erreur L1 :", erreur_L1(Nx, w, w_ex, dx)
        case (2)
            print *, "max |hu|      :", maxval(abs(w(2,1:Nx)))
            print *, "ecart sur h+z :", maxval(w(1,1:Nx) + z(1:Nx)) - minval(w(1,1:Nx) + z(1:Nx))
        end select


        deallocate(x, z, w, w_ex)










    case(2)
        dx = (xmax-xmin)/Nx
        dy = (ymax-ymin)/Ny
        allocate(x(0:Nx+1), y(0:Ny+1), z2(0:Nx+1, 0:Ny+1), w2(3, 0:Nx+1, 0:Ny+1))
        do i = 0, Nx+1
            x(i) = xmin + (i - 0.5_pr)*dx
        end do
        do j = 0, Ny+1
            y(j) = ymin + (j - 0.5_pr)*dy
        end do

        print *, "reussite"
        

        select case (cas)
        case (1)
            call init_barrage_2D(Nx, Ny, x, y, xb, hG, hD, w2, z2)
        case (2)
            call init_lac_repos_2D(Nx, Ny, x, y, 1.9_pr, w2, z2)
        case default
            print *, "Cas-test inconnu :", cas
            stop
        end select
        call ecrire_resultats_2D(Nx, Ny, x, y, w2, z2, "resultats/init2D.dat")

        ! 2. résolution et écriture (pour tous les cas)
        call resolution_2D_BF(Nx, Ny, w2, z2, dx, dy, CFL, Tmax)
        call ecrire_resultats_2D(Nx, Ny, x, y, w2, z2, "resultats/final2D.dat")

        ! 3. vérifications
        select case (cas)
        case (1)
            print *, "h min :", minval(w2(1,1:Nx,1:Ny))
            print *, "masse :", sum(w2(1,1:Nx,1:Ny))*dx*dy
        case (2)
            print *, "max |hu| :", maxval(abs(w2(2,1:Nx,1:Ny)))
            print *, "max |hv| :", maxval(abs(w2(3,1:Nx,1:Ny)))
        end select








    case default
        print *, "Dim non pris en compte :", cas
        stop
    end select

end program main