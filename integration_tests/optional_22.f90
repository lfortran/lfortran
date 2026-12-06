program optional_22
    implicit none
    real(8), allocatable :: x(:,:)
    real(8) :: res

    res = -1.0d0
    call eval(2, 3, x, res)
    if (abs(res - 0.0d0) > 1.0d-14) error stop 1

    allocate(x(2, 3))
    x = 5.0d0
    call eval(2, 3, x, res)
    if (abs(res - 30.0d0) > 1.0d-14) error stop 2
    print *, "ok"
contains
    subroutine eval(m, n, a, out)
        integer, intent(in) :: m, n
        real(8), intent(in), optional :: a(m, n)
        real(8), intent(out) :: out
        if (present(a)) then
            out = sum(a)
        else
            out = 0.0d0
        end if
    end subroutine
end program
