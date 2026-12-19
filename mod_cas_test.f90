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

    subroutine init_bosse(Nx, x, H0, w, z)
        integer, intent(in) :: Nx
        real(pr), dimension(0:), intent(in) :: x
        real(pr), intent(in) :: H0
        real(pr), dimension(:,0:), intent(out) :: w
        real(pr), dimension(0:), intent(out) :: z
        integer :: i

        do i = 0, Nx+1
            if (x(i) > 8.0_pr .and. x(i) < 12.0_pr) then
            z(i) = 0.3_pr - 0.05_pr*(x(i) - 10.0_pr)**2
            else
            z(i) = 0.1_pr
            end if
            w(1,i) = H0 - z(i)
            w(2,i) = 0.0_pr
        end do
    end subroutine init_bosse


    function topo_bosse_2D(x, y) result(z)
        real(pr), intent(in) :: x, y
        real(pr) :: z
        z = 0.1_pr + 1.5_pr*max(0.0_pr, 1.0_pr - ((x-2.5_pr)**2 + (y-0.5_pr)**2)/0.04_pr)
    end function topo_bosse_2D

    subroutine init_barrage_2D(Nx, Ny, x, y, xb, hG, hD, w, z)
        integer, intent(in) :: Nx, Ny
        real(pr), dimension(0:), intent(in) :: x, y
        real(pr), intent(in) :: xb, hG, hD
        real(pr), dimension(:,0:,0:), intent(out) :: w
        real(pr), dimension(0:,0:), intent(out) :: z
        integer :: i, j

        do j = 0, Ny+1
            do i = 0, Nx+1
            z(i,j) = topo_bosse_2D(x(i), y(j))
            if (x(i) < xb) then
                w(1,i,j) = hG
            else
                w(1,i,j) = hD
            end if
            w(2,i,j) = 0.0_pr
            w(3,i,j) = 0.0_pr
            end do
        end do
    end subroutine init_barrage_2D

    subroutine init_lac_repos_2D(Nx, Ny, x, y, H0, w, z)
        integer, intent(in) :: Nx, Ny
        real(pr), dimension(0:), intent(in) :: x, y
        real(pr), intent(in) :: H0
        real(pr), dimension(:,0:,0:), intent(out) :: w
        real(pr), dimension(0:,0:), intent(out) :: z
        integer :: i, j

        do j = 0, Ny+1
            do i = 0, Nx+1
            z(i,j)   = topo_bosse_2D(x(i), y(j))
            w(1,i,j) = H0 - z(i,j)
            w(2,i,j) = 0.0_pr
            w(3,i,j) = 0.0_pr
            end do
        end do
    end subroutine init_lac_repos_2D






end module cas_test