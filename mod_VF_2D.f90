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




    subroutine mise_a_jour_BF_2D(Nx, Ny, w, z, dt, dx, dy)
        integer, intent(in) :: Nx, Ny
        real(pr), dimension(:,0:,0:), intent(inout) :: w
        real(pr), dimension(0:,0:), intent(in) :: z
        real(pr), intent(in) :: dt, dx, dy
        real(pr), dimension(3,0:Nx+1,0:Ny+1) :: W_s
        real(pr), dimension(0:Nx+1,0:Ny+1)   :: Xm
        real(pr), dimension(3,0:Nx,1:Ny)     :: Fx
        real(pr), dimension(0:Nx,1:Ny)       :: Xx, Hx
        real(pr), dimension(3,1:Nx,0:Ny)     :: Fy
        real(pr), dimension(1:Nx,0:Ny)       :: Xy, Hy
        real(pr) :: h_loc, u_loc, v_loc, H_surf
        integer :: i, j

        !
        do j = 0, Ny+1
            do i = 0, Nx+1
            h_loc  = w(1,i,j)
            H_surf = h_loc + z(i,j)
            if (h_loc > eps) then
                u_loc = w(2,i,j)/h_loc
                v_loc = w(3,i,j)/h_loc
            else
                u_loc = 0.0_pr
                v_loc = 0.0_pr
            end if
            W_s(1,i,j) = H_surf
            W_s(2,i,j) = H_surf*u_loc
            W_s(3,i,j) = H_surf*v_loc
            Xm(i,j)    = h_loc/H_surf
            end do
        end do

        !
        do j = 1, Ny
            do i = 0, Nx
            Fx(:,i,j) = flux_HLL_x(W_s(:,i,j), W_s(:,i+1,j))
            if (Fx(1,i,j) > 0.0_pr) then
                Xx(i,j) = Xm(i,j)
                Hx(i,j) = W_s(1,i,j)
            else
                Xx(i,j) = Xm(i+1,j)
                Hx(i,j) = W_s(1,i+1,j)
            end if
            end do
        end do

        
        do j = 0, Ny
            do i = 1, Nx
            Fy(:,i,j) = flux_HLL_y(W_s(:,i,j), W_s(:,i,j+1))
            if (Fy(1,i,j) > 0.0_pr) then
                Xy(i,j) = Xm(i,j)
                Hy(i,j) = W_s(1,i,j)
            else
                Xy(i,j) = Xm(i,j+1)
                Hy(i,j) = W_s(1,i,j+1)
            end if
            end do
        end do

        
        do j = 1, Ny
            do i = 1, Nx
            H_surf = W_s(1,i,j)
            w(:,i,j) = w(:,i,j) - dt/dx*(Xx(i,j)*Fx(:,i,j) - Xx(i-1,j)*Fx(:,i-1,j)) &
                                - dt/dy*(Xy(i,j)*Fy(:,i,j) - Xy(i,j-1)*Fy(:,i,j-1))
            w(2,i,j) = w(2,i,j) + 0.5_pr*g*dt/dx*H_surf* &
                        (Hx(i,j)*(Xx(i,j) - Xm(i,j)) - Hx(i-1,j)*(Xx(i-1,j) - Xm(i,j)))
            w(3,i,j) = w(3,i,j) + 0.5_pr*g*dt/dy*H_surf* &
                        (Hy(i,j)*(Xy(i,j) - Xm(i,j)) - Hy(i,j-1)*(Xy(i,j-1) - Xm(i,j)))
            end do
        end do
    end subroutine mise_a_jour_BF_2D


    subroutine resolution_2D_BF(Nx, Ny, w, z, dx, dy, CFL, Tmax)
        integer, intent(in) :: Nx, Ny
        real(pr), dimension(:,0:,0:), intent(inout) :: w
        real(pr), dimension(0:,0:), intent(in) :: z
        real(pr), intent(in) :: dx, dy, CFL, Tmax
        real(pr) :: t, dt
        integer :: n
        t = 0.0_pr
        n = 0
        do while (t < Tmax)
            call conditions_limites_2D(Nx, Ny, w)
            dt = pas_de_temps_2D(Nx, Ny, w, z, dx, dy, CFL)
            dt = min(dt, Tmax - t)
            call mise_a_jour_BF_2D(Nx, Ny, w, z, dt, dx, dy)
            t = t + dt
            n = n + 1
        end do
        print *, "Fin du calcul 2D : t =", t, " en", n, " pas de temps"
    end subroutine resolution_2D_BF




end module VF_2D