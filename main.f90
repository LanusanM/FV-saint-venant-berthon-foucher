program main

    use parametres
    use maillage
    use cas_test
    use flux
    use VF
    use VF_2D
    use sortie
    use solution_exacte
    implicit none


    integer  :: dim, Nx, Ny, cas, schema
    real(pr) :: xmin, xmax, ymin, ymax, xb, Tmax, CFL, hG, hD, z0


    real(pr) :: q_in, h_out, H0


    real(pr) :: dx, dy
    real(pr), dimension(:),     allocatable :: x, y, z
    real(pr), dimension(:,:),   allocatable :: w, w_ex, z2
    real(pr), dimension(:,:,:), allocatable :: w2


    call read_param("donnees.dat", dim, Nx, Ny, xmin, xmax, ymin, ymax, xb, Tmax, CFL, &
                    cas, hG, hD, z0, schema)
    q_in  = 0.0_pr
    h_out = 0.0_pr

    select case (dim)

    !=======================================================================
    !                                  1D
    !=======================================================================
    case (1)

        call maillage_1D(Nx, xmin, xmax, dx, x)
        allocate(z(0:Nx+1), w(2, 0:Nx+1), w_ex(2, 0:Nx+1))

        ! 1. Condition initiale
        select case (cas)
        case (1)
            call init_rupture_barrage(Nx, x, xb, hG, hD, w, z, z0)
        case (2)
            call init_lac_repos(Nx, x, z0, w, z)
        case (3)   ! bosse, écoulement fluvial (§6.2)
            H0 = 2.0_pr  
            q_in = 4.42_pr  
            h_out = 2.0_pr
            call init_bosse(Nx, x, H0, w, z)
        case (4)   ! bosse, transcritique sans choc (§6.2, Fig. 6)
            H0 = 0.66_pr 
            q_in = 1.53_pr 
            h_out = 0.66_pr
            call init_bosse(Nx, x, H0, w, z)
        case (5)   ! bosse, transcritique avec choc (§6.2, Fig. 8)
            H0 = 0.33_pr  
            q_in = 0.18_pr 
            h_out = 0.33_pr
            call init_bosse(Nx, x, H0, w, z)
        case default
            print *, "Cas-test inconnu :", cas
            stop
        end select
        call ecrire_resultats(Nx, x, w, z, "resultats/init.dat")

        ! 2. Résolution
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

        ! 3. Vérifications
        select case (cas)
        case (1)
            call solution_exacte_barrage(Nx, x, Tmax, xb, hG, hD, w_ex)
            call ecrire_resultats(Nx, x, w_ex, z, "resultats/exacte.dat")
            print *, "Erreur L1     :", erreur_L1(Nx, w, w_ex, dx)
        case (2)
            print *, "max |hu|      :", maxval(abs(w(2,1:Nx)))
            print *, "ecart sur h+z :", maxval(w(1,1:Nx) + z(1:Nx)) - minval(w(1,1:Nx) + z(1:Nx))
        case (3:5)
            print *, "hu min / max  :", minval(w(2,1:Nx)), maxval(w(2,1:Nx))
        end select

        deallocate(x, z, w, w_ex)

    !=======================================================================
    !                                  2D
    !=======================================================================
    case (2)

        call maillage_2D(Nx, Ny, xmin, xmax, ymin, ymax, dx, dy, x, y)
        allocate(z2(0:Nx+1, 0:Ny+1), w2(3, 0:Nx+1, 0:Ny+1))

        ! 1. Condition initiale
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

        ! 2. Résolution (Berthon-Foucher 2D)
        call resolution_2D_BF(Nx, Ny, w2, z2, dx, dy, CFL, Tmax)
        call ecrire_resultats_2D(Nx, Ny, x, y, w2, z2, "resultats/final2D.dat")

        ! 3. Vérifications
        select case (cas)
        case (1)
            print *, "h min    :", minval(w2(1,1:Nx,1:Ny))
            print *, "masse    :", sum(w2(1,1:Nx,1:Ny))*dx*dy
        case (2)
            print *, "max |hu| :", maxval(abs(w2(2,1:Nx,1:Ny)))
            print *, "max |hv| :", maxval(abs(w2(3,1:Nx,1:Ny)))
        end select

        deallocate(x, y, z2, w2)

    case default
        print *, "Dimension non prise en compte :", dim
        stop
    end select

end program main