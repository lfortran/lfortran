! ExternalSymbols with non-empty scope_names (e.g., struct members in a module
! or in a module procedure) must keep their enclosing module and intermediate
! scope names updated when unique_symbols renames scopes.
module mangle_underscore_scope_01_m
    implicit none
    type :: base
        integer :: a = 42
    end type
contains
    subroutine run_nested()
        type, extends(base) :: child
            integer :: b = 7
        end type
        class(base), allocatable :: obj
        allocate(child :: obj)
        select type (obj)
        type is (child)
            if (obj%a /= 42 .or. obj%b /= 7) error stop
        class default
            error stop
        end select
    end subroutine
end module

program mangle_underscore_scope_01
    use mangle_underscore_scope_01_m, only: base, run_nested
    implicit none
    type(base) :: x
    if (x%a /= 42) error stop
    call run_nested()
    print *, "ok"
end program
