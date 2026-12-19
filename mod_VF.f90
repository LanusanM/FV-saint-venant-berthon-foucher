module VF

    use parametres
    implicit none

    contains

    function flux_function(w) result(f)
        real(pr), dimension(2), intent(in) :: w
        real(pr), dimension(2) :: f
        real(pr) :: h, u

        h = w(1)
        if (h > eps) then
            u = w(2) / h
        else
            u = 0.0_pr                                   ! maille sèche
        end if

        f(1) = h * u                                    ! flux de masse : hu
        f(2) = h * u*u + 0.5_pr * g * h*h
    end function flux_function





      !> Flux numérique HLL entre un état gauche wG et un état droit wD
    function flux_HLL(wG, wD) result(F)
        real(pr), dimension(2), intent(in) :: wG, wD   ! (h, hu) à gauche et à droite de l'interface
        real(pr), dimension(2)             :: F
        real(pr) :: hG, uG, cG, hD, uD, cD, lm, lp

        
        hG = wG(1)
        hD = wD(1)
        uG = 0.0_pr
        uD = 0.0_pr
        if (hG > eps) uG = wG(2) / hG
        if (hD > eps) uD = wD(2) / hD
        cG = sqrt(g * max(hG, 0.0_pr))
        cD = sqrt(g * max(hD, 0.0_pr))

        
        lm = min(uG - cG, uD - cD)
        lp = max(uG + cG, uD + cD)

        if (lp - lm < eps) then
        F = 0.0_pr                                  ! deux états secs : aucun flux
        else if (lm >= 0.0_pr) then
        F = flux_function(wG)                       ! toutes les ondes vont à droite
        else if (lp <= 0.0_pr) then
        F = flux_function(wD)                       ! toutes les ondes vont à gauche
        else
        F = ( lp*flux_function(wG) - lm*flux_function(wD) &
                + lp*lm*(wD - wG) ) / (lp - lm)       ! état intermédiaire HLL
        end if
    end function flux_HLL




    subroutine conditions_limites(Nx,w)
        integer, intent(in) :: Nx
        real(pr), dimension(:,0:), intent(out) :: w

        w(:,0) = w(:,1)
        w(:,Nx+1) = w(:,Nx)


    end subroutine conditions_limites


    subroutine conditions_limites_bosse(Nx, w, q_in, h_out)
        integer, intent(in) :: Nx
        real(pr), dimension(:,0:), intent(inout) :: w
        real(pr), intent(in) :: q_in, h_out

        w(1,0) = w(1,1)
        w(2,0) = q_in

        w(1,Nx+1) = h_out
        w(2,Nx+1) = w(2,Nx)
    end subroutine conditions_limites_bosse



    function pas_de_temps(Nx, w, dx, CFL) result(dt)
        integer, intent(in) :: Nx
        real(pr), dimension(:,0:), intent(in) :: w
        real(pr), intent(in) :: dx, CFL
        real(pr) :: dt, vmax, h, u
        integer :: i

        vmax = 0._pr

        do i = 1, Nx
            h = w(1,i)
            if (h<eps) then
                u = 0._pr
            else
                u = w(2,i)/h
            end if
            if (abs(u) + sqrt(g*h) > vmax) then
                vmax = abs(u) + sqrt(g*h)
            end if
        end do

        dt = CFL * dx/vmax  
    end function pas_de_temps


    subroutine mise_a_jour(Nx, w, dt, dx)
        integer, intent(in) :: Nx
        real(pr), intent(in) :: dt, dx
        real(pr), dimension(:,0:), intent(inout) :: w
        real(pr), dimension(2, 0:Nx) :: F
        integer :: i

        do i= 0, Nx
            F(:,i) = flux_HLL(w(:,i),w(:,i+1))
        end do

        do i = 1, Nx
            w(:,i) = w(:,i) - dt/dx * (F(:,i) - F(:,i-1))
        end do

    end subroutine mise_a_jour



    subroutine resolution_1D(Nx, w, dx, CFL, Tmax)
        integer, intent(in) :: Nx
        real(pr), dimension(:,0:), intent(inout) :: w
        real(pr), intent(in) :: dx, CFL, Tmax
        real(pr) :: dt, t
        integer :: n

        t = 0._pr
        n = 0
        do while (t < Tmax)
            call conditions_limites(Nx,w)
            dt = pas_de_temps(Nx,w,dx, CFL)
            dt = min(dt, Tmax - t)
            call mise_a_jour(Nx, w, dt, dx)
            t = t + dt
            n = n + 1
        end do

        print *, "Fin du calcul : t =", t, " en", n, "pas de temps"

    end subroutine resolution_1D







    subroutine mise_a_jour_BF(Nx, w, z, dt, dx)
        integer,                   intent(in)    :: Nx
        real(pr), dimension(:,0:), intent(inout) :: w        
        real(pr), dimension(0:),   intent(in)    :: z        
        real(pr),                  intent(in)    :: dt, dx
        real(pr), dimension(2, 0:Nx+1) :: W_s      
        real(pr), dimension(0:Nx+1)    :: Xm       
        real(pr), dimension(2, 0:Nx)   :: F        
        real(pr), dimension(0:Nx)      :: Xi, Hi   
        real(pr) :: h_loc, u_loc, H_surf
        integer  :: i

        do i = 0, Nx+1
        h_loc  = w(1,i)
        H_surf = h_loc + z(i)                    
        if (h_loc > eps) then
            u_loc = w(2,i) / h_loc
        else
            u_loc = 0.0_pr                         
        end if
        W_s(1,i) = H_surf
        W_s(2,i) = H_surf * u_loc                 
        Xm(i)    = h_loc / H_surf                 
        end do

        
        do i = 0, Nx
        F(:,i) = flux_HLL(W_s(:,i), W_s(:,i+1))
        if (F(1,i) > 0.0_pr) then                 
            Xi(i) = Xm(i)
            Hi(i) = W_s(1,i)
        else                                      
            Xi(i) = Xm(i+1)
            Hi(i) = W_s(1,i+1)
        end if
        end do

        do i = 1, Nx
        w(:,i) = w(:,i) - dt/dx * ( Xi(i)*F(:,i) - Xi(i-1)*F(:,i-1) )
        w(2,i) = w(2,i) + 0.5_pr*g*dt/dx * Hi(i-1)*Hi(i) * ( Xi(i) - Xi(i-1) )   ! terme source
        end do
    end subroutine mise_a_jour_BF



    subroutine resolution_1D_BF(Nx, w, z, dx, CFL, Tmax, cas, q_in, h_out)
        integer, intent(in) :: Nx, cas
        real(pr), dimension(:,0:), intent(inout) :: w
        real(pr), dimension(0:), intent(in) :: z
        real(pr), intent(in) :: dx, CFL, Tmax, q_in, h_out
        real(pr) :: dt, t
        integer :: n


        t = 0._pr
        n = 0
        do while (t < Tmax)
            if (cas == 3) then
                call conditions_limites_bosse(Nx, w, q_in, h_out)
            else
                call conditions_limites(Nx, w)
            end if
            dt = pas_de_temps(Nx,w,dx, CFL)
            dt = min(dt, Tmax - t)
            call mise_a_jour_BF(Nx, w, z, dt, dx)
            t = t + dt
            n = n + 1
        end do

        print *, "Fin du calcul : t =", t, " en", n, "pas de temps"

    end subroutine resolution_1D_BF





    function flux_x_2D(w) result(f)
        real(pr), dimension(3), intent(in) :: w
        real(pr), dimension(3) :: f
        real(pr) :: h, u, v

        h = w(1)
        if (h > eps) then
            u = w(2)/h
            v = w(3)/h
        else
            u = 0.0_pr
            v = 0.0_pr
        end if
        f(1) = h*u
        f(2) = h*u*u + 0.5_pr*g*h*h
        f(3) = h*u*v
    end function flux_x_2D

    ! Flux HLL à travers une face verticale (normale selon x)
    function flux_HLL_x(wG, wD) result(F)
        real(pr), dimension(3), intent(in) :: wG, wD
        real(pr), dimension(3) :: F, fG, fD
        real(pr) :: hG, hD, uG, uD, cG, cD, lm, lp

        hG = wG(1)
        hD = wD(1)
        uG = 0.0_pr
        uD = 0.0_pr
        if (hG > eps) uG = wG(2)/hG
        if (hD > eps) uD = wD(2)/hD
        cG = sqrt(g*max(hG, 0.0_pr))
        cD = sqrt(g*max(hD, 0.0_pr))

        lm = min(uG - cG, uD - cD)
        lp = max(uG + cG, uD + cD)

        fG = flux_x_2D(wG)
        fD = flux_x_2D(wD)

        if (lp - lm < eps) then
            F = 0.0_pr
        else if (lm >= 0.0_pr) then
            F = fG
        else if (lp <= 0.0_pr) then
            F = fD
        else
            F = (lp*fG - lm*fD + lp*lm*(wD - wG))/(lp - lm)
        end if
    end function flux_HLL_x

    ! Flux HLL à travers une face horizontale (normale selon y)
    function flux_HLL_y(wB, wH) result(F)
        real(pr), dimension(3), intent(in) :: wB, wH   
        real(pr), dimension(3) :: F, Fp

        
        Fp = flux_HLL_x( (/ wB(1), wB(3), wB(2) /), (/ wH(1), wH(3), wH(2) /) )
        F  = (/ Fp(1), Fp(3), Fp(2) /)
    end function flux_HLL_y

    
end module VF

