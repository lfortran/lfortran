module separate_compilation_86a
    implicit none
    type :: foo
        integer :: i
    end type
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
end module
