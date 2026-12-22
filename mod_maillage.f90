module maillage

    use parametres
    implicit none

    contains

    subroutine maillage_1D(Nx, xmin, xmax, dx, x)
        integer, intent(in) :: Nx
        real(pr), intent(in) :: xmin, xmax
        real(pr), intent(out) :: dx
        real(pr), dimension(:), allocatable, intent(out) :: x
        integer :: i

        dx = (xmax - xmin)/Nx
        allocate(x(0:Nx+1))
        do i = 0, Nx+1
        x(i) = xmin + (i - 0.5_pr)*dx
        end do
    end subroutine maillage_1D

    subroutine maillage_2D(Nx, Ny, xmin, xmax, ymin, ymax, dx, dy, x, y)
        integer, intent(in) :: Nx, Ny
        real(pr), intent(in) :: xmin, xmax, ymin, ymax
        real(pr), intent(out) :: dx, dy
        real(pr), dimension(:), allocatable, intent(out) :: x, y

        call maillage_1D(Nx, xmin, xmax, dx, x)
        call maillage_1D(Ny, ymin, ymax, dy, y)
    end subroutine maillage_2D

end module maillage
