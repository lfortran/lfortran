module template_inline_rename_01_m
    implicit none
contains
    template function remote_f{t}(x) result(r)
        deferred type :: t
        type(t), intent(in) :: x
        type(t) :: r
        r = x
    end function

    template subroutine remote_s{t}(x, y)
        deferred type :: t
        type(t), intent(in) :: x
        type(t), intent(out) :: y
        y = x
    end subroutine

    ! Unrelated module procedure whose name collides with a caller's local
    ! rename; lookup inside the template must use the template's own name
    ! rather than walking up into the enclosing module scope.
    function shadowed_f(x) result(r)
        integer, intent(in) :: x
        integer :: r
        r = -999
    end function
end module

program template_inline_rename_01
    use template_inline_rename_01_m, only: local_f => remote_f, &
        local_s => remote_s, shadowed_f => remote_f
    implicit none
    integer :: i, j
    real :: x, y

    i = local_f{integer}(5)
    print *, i
    if (i /= 5) error stop

    x = local_f{real}(2.5)
    print *, x
    if (abs(x - 2.5) > 1.0e-6) error stop

    call local_s{integer}(7, j)
    print *, j
    if (j /= 7) error stop

    call local_s{real}(3.5, y)
    print *, y
    if (abs(y - 3.5) > 1.0e-6) error stop

    i = shadowed_f{integer}(11)
    print *, i
    if (i /= 11) error stop

    call test_rename_without_only()
contains
    subroutine test_rename_without_only()
        use template_inline_rename_01_m, f_alias => remote_f, s_alias => remote_s
        integer :: a, b
        a = f_alias{integer}(42)
        if (a /= 42) error stop
        call s_alias{integer}(43, b)
        if (b /= 43) error stop
    end subroutine
end program
