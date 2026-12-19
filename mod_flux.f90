module flux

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


end module flux

