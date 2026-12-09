module spec_expr_13_mod
    implicit none
contains

    function f_sum(n, lnz, li) result(s)
        integer, intent(in) :: n, lnz(n)
        integer, intent(out) :: li(sum(lnz))
        integer :: s
        li = 1
        s = size(li)
    end function f_sum

    function f_sum_section_local(n, lnz) result(s)
        integer, intent(in) :: n, lnz(n)
        integer :: li(sum(lnz(1:n)))
        integer :: s
        li = 2
        s = size(li)
    end function f_sum_section_local

    subroutine sub_minval(nband, n, out_size)
        integer, intent(in) :: n
        integer, intent(in) :: nband(n)
        integer, intent(out) :: out_size
        real(8) :: err(minval(nband))
        err = 0.0d0
        out_size = size(err)
    end subroutine sub_minval

    subroutine sub_lbound(lb, ub, a, out_size)
        integer, intent(in) :: lb, ub
        integer, intent(in) :: a(lb:ub)
        integer, intent(out) :: out_size
        integer :: b(sum(a))
        b = 0
        out_size = size(b)
    end subroutine sub_lbound

end module spec_expr_13_mod

program spec_expr_13
    use spec_expr_13_mod
    implicit none
    integer :: n, lnz(3), li(6), nband(4), a(2:4), out_size

    n = 3
    lnz = [2, 3, 1]
    if (f_sum(n, lnz, li) /= 6) error stop 1
    if (sum(li) /= 6) error stop 2

    if (f_sum_section_local(n, lnz) /= 6) error stop 3

    nband = [3, 4, 5, 6]
    call sub_minval(nband, 4, out_size)
    if (out_size /= 3) error stop 4

    a = [1, 2, 4]
    call sub_lbound(2, 4, a, out_size)
    if (out_size /= 7) error stop 5

    print *, "ok"
end program spec_expr_13
