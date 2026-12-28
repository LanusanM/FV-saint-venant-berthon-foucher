module VF

    use parametres
    use flux
    implicit none

    contains

    subroutine conditions_limites(Nx,w)
        integer, intent(in) :: Nx
        real(pr), dimension(:,0:), intent(inout) :: w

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

        vmax = eps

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



    function pas_de_temps_BF(Nx, w, z, dx, CFL) result(dt)
        integer, intent(in) :: Nx
        real(pr), dimension(:,0:), intent(in) :: w
        real(pr), dimension(0:), intent(in) :: z
        real(pr), intent(in) :: dx, CFL
        real(pr) :: dt, vmax, u
        integer :: i

        vmax = eps
        do i = 1, Nx
            u = 0.0_pr
            if (w(1,i) > eps) u = w(2,i)/w(1,i)
                vmax = max(vmax, abs(u) + sqrt(g*(w(1,i) + z(i))))   ! c = sqrt(g*H), H = h + z
        end do
        dt = CFL*dx/vmax
    end function pas_de_temps_BF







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
            if (cas >= 3) then
                call conditions_limites_bosse(Nx, w, q_in, h_out)
            else
                call conditions_limites(Nx, w)
            end if
            dt = pas_de_temps_BF(Nx, w, z, dx, CFL)
            dt = min(dt, Tmax - t)
            call mise_a_jour_BF(Nx, w, z, dt, dx)
            t = t + dt
            n = n + 1
        end do

        print *, "Fin du calcul : t =", t, " en", n, "pas de temps"

    end subroutine resolution_1D_BF

    function minmod(a, b) result(m)
        real(pr), intent(in) :: a, b
        real(pr) :: m

        if (a*b <= 0.0_pr) then
            m = 0.0_pr
        else if (abs(a) < abs(b)) then
            m = a
        else
            m = b
        end if
    end function minmod


    ! Schéma de Berthon-Foucher d'ordre 2 (MUSCL), formule (4.4) de l'article
    subroutine mise_a_jour_BF_MUSCL(Nx, w, z, dt, dx)
        integer, intent(in) :: Nx
        real(pr), dimension(:,0:), intent(inout) :: w
        real(pr), dimension(0:), intent(in) :: z
        real(pr), intent(in) :: dt, dx

        real(pr), dimension(0:Nx+1) :: h, q, H_s          
        real(pr), dimension(0:Nx+1) :: sh, sq, sHs         
        real(pr), dimension(2,0:Nx+1) :: Wm, Wp            
        real(pr), dimension(0:Nx+1) :: hm, hp, Xm, Xp     
        real(pr), dimension(2,0:Nx) :: F                   
        real(pr), dimension(0:Nx) :: Xf, Hf                
        real(pr), dimension(2) :: Fint
        real(pr) :: qm, qp, Hm_, Hp_, um, up, Xc, Hc
        integer :: i

        
        do i = 0, Nx+1
            h(i)   = w(1,i)
            q(i)   = w(2,i)
            H_s(i) = w(1,i) + z(i)
        end do

       
        sh = 0.0_pr
        sq = 0.0_pr
        sHs = 0.0_pr
        do i = 1, Nx
        sh(i) = minmod(h(i) - h(i-1),     h(i+1) - h(i))
        sq(i) = minmod(q(i) - q(i-1),     q(i+1) - q(i))
        sHs(i) = minmod(H_s(i) - H_s(i-1), H_s(i+1) - H_s(i))
        end do

       
        do i = 0, Nx+1
            hm(i) = h(i) - 0.5_pr*sh(i)
            hp(i) = h(i) + 0.5_pr*sh(i)
            qm    = q(i) - 0.5_pr*sq(i)
            qp    = q(i) + 0.5_pr*sq(i)
            Hm_   = H_s(i) - 0.5_pr*sHs(i)
            Hp_   = H_s(i) + 0.5_pr*sHs(i)
            um = 0.0_pr
            up = 0.0_pr
            if (hm(i) > eps) um = qm/hm(i)
            if (hp(i) > eps) up = qp/hp(i)
            Wm(1,i) = Hm_
            Wm(2,i) = Hm_*um
            Wp(1,i) = Hp_
            Wp(2,i) = Hp_*up
            Xm(i) = hm(i)/Hm_
            Xp(i) = hp(i)/Hp_
        end do

       
        do i = 0, Nx
            F(:,i) = flux_HLL(Wp(:,i), Wm(:,i+1))
            if (F(1,i) > 0.0_pr) then
                Xf(i) = Xp(i)
                Hf(i) = Wp(1,i)
            else
                Xf(i) = Xm(i+1)
                Hf(i) = Wm(1,i+1)
            end if
        end do


        do i = 1, Nx
            Fint = flux_HLL(Wm(:,i), Wp(:,i))
            if (Fint(1) > 0.0_pr) then
                Xc = Xm(i)
                Hc = Wm(1,i)
            else
                Xc = Xp(i)
                Hc = Wp(1,i)
            end if
            w(:,i) = w(:,i) - dt/dx*(Xf(i)*F(:,i) - Xf(i-1)*F(:,i-1))
            w(2,i) = w(2,i) + 0.5_pr*g*dt/dx*( Hc*Hf(i-1)*(Xc - Xf(i-1)) + Hc*Hf(i)*(Xf(i) - Xc) )
        end do
    end subroutine mise_a_jour_BF_MUSCL


  subroutine resolution_1D_BF_MUSCL(Nx, w, z, dx, CFL, Tmax, cas, q_in, h_out)
    integer, intent(in) :: Nx, cas
    real(pr), dimension(:,0:), intent(inout) :: w
    real(pr), dimension(0:), intent(in) :: z
    real(pr), intent(in) :: dx, CFL, Tmax, q_in, h_out
    real(pr) :: t, dt

    t = 0.0_pr
    do while (t < Tmax)
      if (cas >= 3) then
        call conditions_limites_bosse(Nx, w, q_in, h_out)
      else
        call conditions_limites(Nx, w)
      end if
      dt = pas_de_temps_BF(Nx, w, z, dx, CFL)
      dt = min(dt, Tmax - t)
      call mise_a_jour_BF_MUSCL(Nx, w, z, dt, dx)
      t = t + dt
    end do
  end subroutine resolution_1D_BF_MUSCL


    
end module VF

