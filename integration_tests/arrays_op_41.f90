module arrays_op_41_mod
    implicit none
contains
    pure integer function sum3(x)
        integer, intent(in) :: x(3)
        sum3 = sum(x)
    end function sum3

    integer function diff_sum(a, b)
        integer, intent(in) :: a(3), b(3)
        diff_sum = sum(b - a)
    end function diff_sum

    function make_sized(x) result(res)
        integer, intent(in) :: x(3)
        integer :: res(x(1))
        res = sum(x)
    end function make_sized

    elemental integer function inc(x)
        integer, intent(in) :: x
        inc = x + 1
    end function inc

    subroutine check(y, k, m)
        integer, intent(in) :: y(3), k, m(3)
        integer :: r(2)

        if (sum3(y - 1) /= 0) error stop 1
        if (sum3(y - k) /= -3) error stop 2
        if (diff_sum(y - m, y + m) /= 12) error stop 3
        if (sum(inc(y - 1)) /= 3) error stop 4

        r = make_sized(y + 1)
        if (any(r /= 6)) error stop 5
    end subroutine check
end module arrays_op_41_mod

program arrays_op_41
    use arrays_op_41_mod
    implicit none
    call check([1, 1, 1], 2, [1, 2, 3])
    print *, "ok"
end program arrays_op_41
