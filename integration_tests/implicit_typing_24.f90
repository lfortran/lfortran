module implicit_typing_24_mod
    implicit none
contains
    subroutine sub(mid, nmid)
        real, intent(in) :: mid(nmid)
        integer, intent(in) :: nmid
        if (size(mid) /= nmid) error stop
        if (abs(mid(1) - 1.0) > 1.0e-6) error stop
        if (abs(mid(nmid) - 2.0) > 1.0e-6) error stop
    end subroutine

    subroutine sub_2d(a, lo, hi, cols)
        real, intent(in) :: a(lo:hi, cols)
        integer, intent(in) :: lo, hi, cols
        if (lbound(a, 1) /= lo) error stop
        if (ubound(a, 1) /= hi) error stop
        if (size(a, 2) /= cols) error stop
        if (abs(a(hi, cols) - 6.0) > 1.0e-6) error stop
    end subroutine
end module

program implicit_typing_24
    use implicit_typing_24_mod
    implicit none
    real :: x(2) = [1.0, 2.0]
    real :: mat(3, 2) = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [3, 2])
    call sub(x, 2)
    call sub_2d(mat, 0, 2, 2)
    call sub_local(x, 2)
    print *, "ok"
contains
    subroutine sub_local(b, size_b)
        implicit none
        real, intent(in) :: b(size_b)
        integer, intent(in) :: size_b
        if (size(b) /= size_b) error stop
        if (abs(b(size_b) - 2.0) > 1.0e-6) error stop
    end subroutine
end program
