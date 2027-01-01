module modules_107_foo
    implicit none
contains
    subroutine helper(x)
        integer, intent(out) :: x
        x = 42
    end subroutine
end module

! Host module defines a derived type with the same name as a USEd module
module modules_107_type_host
    implicit none
    type :: modules_107_foo
        integer :: val = 0
    end type
contains
    subroutine run_type(x)
        use modules_107_foo, only: h => helper
        integer, intent(out) :: x
        call h(x)
    end subroutine

    subroutine set_val(f, x)
        type(modules_107_foo), intent(inout) :: f
        integer, intent(in) :: x
        f%val = x
    end subroutine
end module

! Host module defines a variable with the same name as a USEd module
module modules_107_var_host
    implicit none
    integer :: modules_107_foo = 7
contains
    subroutine run_var(x)
        use modules_107_foo, only: h => helper
        integer, intent(out) :: x
        call h(x)
    end subroutine

    function get_var() result(r)
        integer :: r
        r = modules_107_foo
    end function
end module

! Host module defines a procedure with the same name as a USEd module
module modules_107_proc_host
    implicit none
contains
    subroutine modules_107_foo(x)
        integer, intent(inout) :: x
        x = x + 10
    end subroutine

    subroutine run_proc(x)
        use modules_107_foo, only: h => helper
        integer, intent(out) :: x
        call h(x)
    end subroutine

    subroutine bump_proc(x)
        integer, intent(inout) :: x
        call modules_107_foo(x)
    end subroutine
end module

program modules_107
    use modules_107_type_host, only: modules_107_foo, run_type, set_val
    use modules_107_var_host, only: run_var, get_var
    use modules_107_proc_host, only: run_proc, bump_proc
    implicit none
    type(modules_107_foo) :: f
    integer :: x, y

    call run_type(x)
    call set_val(f, x)
    if (x /= 42 .or. f%val /= 42) error stop

    call run_var(x)
    if (x + get_var() /= 49) error stop

    call run_proc(x)
    call bump_proc(x)
    if (x /= 52) error stop

    call internal_caller(y)
    if (y /= 42) error stop

    ! USE inside a BLOCK when the enclosing scope has a local entity of the same name
    block
        use modules_107_foo, only: block_helper => helper
        integer :: z
        call block_helper(z)
        if (z /= 42) error stop
    end block

    print *, "ok"
contains
    subroutine internal_caller(res)
        use modules_107_foo, only: ih => helper
        integer, intent(out) :: res
        call ih(res)
    end subroutine
end program
