module cas_test

    use parametres
    implicit none

    contains


    subroutine init_rupture_barrage(Nx, x, xb, hL, hR, w, z, z0)
        integer, intent(in) :: Nx
        real(pr), dimension(0:), intent(in) :: x
        real(pr), intent(in) :: xb, hL, hR, z0
        real(pr), dimension(:,0:), intent(out) :: w
        real(pr), dimension(0:), intent(out) :: z
        integer :: i

        do i= 0, Nx+1
            if (x(i)<xb) then
                w(1,i) = hL
            else 
                w(1,i) = hR
            end if
            w(2,i) = 0._pr
            z(i)= z0
        end do

    end subroutine init_rupture_barrage

    subroutine init_lac_repos(Nx, x, z0, w, z)
        integer, intent(in) :: Nx
        real(pr), dimension(0:), intent(in) :: x
        real(pr), intent(in) :: z0
        real(pr), dimension(:,0:), intent(out) :: w
        real(pr), dimension(0:), intent(out) :: z
        real(pr), parameter :: H_lac = 1.0_pr
        real(pr) :: xc
        integer :: i

        xc = 0.5_pr*(x(1) + x(Nx))   

        do i = 0, Nx+1
            z(i)   = z0 + 0.5_pr*max(0.0_pr, 1.0_pr - ((x(i) - xc)/1.5_pr)**2)
            w(1,i) = H_lac - z(i)   
            w(2,i) = 0.0_pr         
        end do
    end subroutine init_lac_repos







end module cas_test