module finalization_69_mod
    implicit none
    integer :: final_count = 0
    integer :: seen_in_outer = -1

    type :: box_t
        integer :: val = 0
    contains
        final :: box_final
    end type

contains

    subroutine box_final(self)
        type(box_t), intent(inout) :: self
        final_count = final_count + 1
        self%val = -1
    end subroutine

    function make_box(v) result(r)
        integer, intent(in) :: v
        type(box_t) :: r
        r%val = v
    end function

    integer function g(x)
        type(box_t), intent(in) :: x
        g = x%val * 2
    end function

    integer function h(n)
        integer, intent(in) :: n
        h = n + 3
    end function

    integer function f(n)
        integer, intent(in) :: n
        seen_in_outer = final_count
        f = n + 1
    end function

    integer function f2(a, b)
        integer, intent(in) :: a, b
        seen_in_outer = final_count
        f2 = a + b
    end function

    function g_str(x) result(s)
        type(box_t), intent(in) :: x
        character(len=2) :: s
        if (x%val == 5) then
            s = "ok"
        else
            s = "no"
        end if
    end function

    integer function f_str(s)
        character(len=*), intent(in) :: s
        seen_in_outer = final_count
        if (s == "ok") then
            f_str = 1
        else
            f_str = 0
        end if
    end function

end module

program finalization_69
    use finalization_69_mod
    implicit none
    integer :: res

    ! Single nested impure call with finalizable function reference
    final_count = 0
    seen_in_outer = -1
    res = f(g(make_box(21)))
    if (res /= 43) error stop 1
    if (seen_in_outer /= 0) error stop 2
    if (final_count /= 1) error stop 3

    ! Deeper nesting of impure scalar calls
    final_count = 0
    seen_in_outer = -1
    res = f(h(g(make_box(10))))
    if (res /= 24) error stop 4
    if (seen_in_outer /= 0) error stop 5
    if (final_count /= 1) error stop 6

    ! Multiple nested finalizable arguments in the same outer call
    final_count = 0
    seen_in_outer = -1
    res = f2(g(make_box(3)), g(make_box(4)))
    if (res /= 14) error stop 7
    if (seen_in_outer /= 0) error stop 8
    if (final_count /= 2) error stop 9

    ! Impure character-returning function with finalizable argument
    final_count = 0
    seen_in_outer = -1
    res = f_str(g_str(make_box(5)))
    if (res /= 1) error stop 10
    if (seen_in_outer /= 0) error stop 11
    if (final_count /= 1) error stop 12

    print *, "ok"
end program
