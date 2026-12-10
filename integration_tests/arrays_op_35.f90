module arrays_op_35_mod
    implicit none
contains
    subroutine sub(x, n, res)
        integer, intent(in) :: n
        real, intent(in) :: x(n)
        real, intent(out) :: res
        real :: dcdx(lbound(x, 1):ubound(x, 1))
        dcdx = x * 2.0
        res = sum(dcdx)
    end subroutine sub
end module arrays_op_35_mod

program arrays_op_35
    use arrays_op_35_mod
    implicit none
    real :: x(3), res
    x = [1.0, 2.0, 3.0]
    call sub(x, 3, res)
    print *, res
    if (abs(res - 12.0) > 1.0e-6) error stop
end program arrays_op_35
