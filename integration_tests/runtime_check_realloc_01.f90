program runtime_check_realloc_01
    integer, allocatable :: a(:)
    integer :: b(3)
    integer :: i, flag, value
    b = [4, 5, 6]
    i = 1
    ! The fixed-size element does not depend on i, so the check can run
    ! before set_i. The allocatable element cannot: make_a allocates it.
    call take(set_i(i), b(1), flag, value)
    if (flag /= 1) error stop 1
    if (value /= 4) error stop 2
    call take(make_a(a), a(1), flag, value)
    if (flag /= 1) error stop 3
    if (value /= 10) error stop 4
contains
    integer function set_i(n)
        integer, intent(inout) :: n
        n = 0
        set_i = 1
    end function

    integer function make_a(x)
        integer, allocatable, intent(inout) :: x(:)
        allocate(x(3))
        x = [10, 20, 30]
        make_a = 1
    end function

    subroutine take(flag_in, value_in, flag_out, value_out)
        integer, intent(in) :: flag_in, value_in
        integer, intent(out) :: flag_out, value_out
        flag_out = flag_in
        value_out = value_in
    end subroutine
end program
