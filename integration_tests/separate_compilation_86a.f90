module separate_compilation_86a
    implicit none
    type :: foo
        integer :: i
    end type
    ! A separate module procedure gives the module a submodule, so its
    ! procedure bodies are written to the .mod and stripped on load.
    interface
        module subroutine set_i(x, v)
            type(foo), intent(inout) :: x
            integer, intent(in) :: v
        end subroutine
    end interface
contains
    logical function s_lessthan(x, y) result(less)
        class(foo), target, intent(in) :: x, y
        less = default_less_than(x, y)
    contains
        logical function default_less_than(x, y) result(less)
            class(foo), target, intent(in) :: x, y
            type :: local_wrapper
                class(foo), pointer :: item
            end type
            type(local_wrapper) :: wrapx, wrapy
            wrapx%item => x
            wrapy%item => y
            less = wrapx%item%i < wrapy%item%i
        end function
    end function

    integer function block_type(x) result(r)
        type(foo), intent(in) :: x
        r = inner(x)
    contains
        integer function inner(x) result(r)
            type(foo), intent(in) :: x
            block
                type :: block_local
                    integer :: v
                end type
                type(block_local) :: b
                b%v = x%i + 1
                r = b%v
            end block
        end function
    end function

    integer function host_param_type(x) result(r)
        type(foo), intent(in) :: x
        integer, parameter :: n = 3
        r = inner(x) + sibling()
    contains
        integer function inner(x) result(r)
            type(foo), intent(in) :: x
            type :: sized_local
                integer :: a(n)
            end type
            type(sized_local) :: w
            w%a = x%i
            r = sum(w%a)
        end function

        integer function sibling() result(r)
            r = 100
        end function
    end function
end module

submodule (separate_compilation_86a) separate_compilation_86a_impl
    implicit none
contains
    module subroutine set_i(x, v)
        type(foo), intent(inout) :: x
        integer, intent(in) :: v
        x%i = v
    end subroutine
end submodule
