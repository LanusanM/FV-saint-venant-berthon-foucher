module VF_2D

    use parametres
    use flux
    implicit none 

    contains

    subroutine conditions_limites_2D(Nx, Ny, w)
        integer, intent(in) :: Nx, Ny
        real(pr), dimension(:,0:,0:), intent(inout) :: w
        integer :: i, j

        do j = 1, Ny
            w(1,0,j)    =  w(1,1,j)
            w(2,0,j)    = -w(2,1,j)
            w(3,0,j)    =  w(3,1,j)
            w(1,Nx+1,j) =  w(1,Nx,j)
            w(2,Nx+1,j) = -w(2,Nx,j)
            w(3,Nx+1,j) =  w(3,Nx,j)
        end do

        do i = 1, Nx
            w(1,i,0)    =  w(1,i,1)
            w(2,i,0)    =  w(2,i,1)
            w(3,i,0)    = -w(3,i,1)
            w(1,i,Ny+1) =  w(1,i,Ny)
            w(2,i,Ny+1) =  w(2,i,Ny)
            w(3,i,Ny+1) = -w(3,i,Ny)
        end do
    end subroutine conditions_limites_2D


    function pas_de_temps_2D(Nx, Ny, w, z, dx, dy, CFL) result(dt)
        integer, intent(in) :: Nx, Ny
        real(pr), dimension(:,0:,0:), intent(in) :: w
        real(pr), dimension(0:,0:), intent(in) :: z
        real(pr), intent(in) :: dx, dy, CFL
        real(pr) :: dt, h, u, v, c, smax
        integer :: i, j

        smax = eps
        do j = 1, Ny
            do i = 1, Nx
            h = w(1,i,j)
            u = 0.0_pr
            v = 0.0_pr
            if (h > eps) then
                u = w(2,i,j)/h
                v = w(3,i,j)/h
            end if
            c = sqrt(g*(h + z(i,j)))
            smax = max(smax, (abs(u) + c)/dx + (abs(v) + c)/dy)
            end do
        end do
        dt = CFL/smax
    end function pas_de_temps_2D









end module VF_2D