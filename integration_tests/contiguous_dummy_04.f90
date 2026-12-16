module contiguous_dummy_04_m
    use iso_c_binding, only: c_loc, c_f_pointer
    implicit none
contains
    function sum_zero_based(a) result(s)
        integer, intent(in) :: a(0:)
        integer :: s, i
        s = 0
        do i = 0, size(a) - 1
            s = s + a(i)
        end do
    end function sum_zero_based

    subroutine add_one_contiguous(p, n, s)
        integer, intent(in) :: n
        integer, target, intent(inout) :: p(n)
        integer, intent(out) :: s
        integer, pointer, contiguous :: ptr(:)
        call c_f_pointer(c_loc(p(1)), ptr, [n])
        ptr(0:n-1) => ptr
        ptr(0:n-1) = ptr(0:n-1) + 1
        s = sum_zero_based(ptr)
    end subroutine add_one_contiguous
end module contiguous_dummy_04_m

program contiguous_dummy_04
    use contiguous_dummy_04_m, only: add_one_contiguous
    implicit none
    integer :: buf(5), s
    buf = [1, 2, 3, 4, 5]
    call add_one_contiguous(buf, 5, s)
    if (s /= 20) error stop
    if (any(buf /= [2, 3, 4, 5, 6])) error stop
end program contiguous_dummy_04
