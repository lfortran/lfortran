! Typed ALLOCATE inside Fortran 202Y templates:
! 1. Derived type declared in the template (including when instantiated on
!    demand via ONLY: without naming the derived type).
! 2. Derived type declared locally inside a template procedure.
! 3. Derived type declared in the template's host module, instantiated in a
!    module that does not USE the derived type (and shadows its name).

module template_allocate_01_m
    implicit none

    type :: host_base_t
        integer :: a = 10
    contains
        procedure :: get => host_base_get
    end type

    type, extends(host_base_t) :: host_child_t
        integer :: b = 20
    contains
        procedure :: get => host_child_get
    end type

    template tm_struct {t}
        deferred type :: t

        type, abstract :: base_t
        contains
            procedure(iget), deferred :: get
        end type

        abstract interface
            integer function iget(self)
                import :: base_t
                class(base_t), intent(in) :: self
            end function
        end interface

        type, extends(base_t) :: child_t
            type(t) :: val
            integer :: tag = 77
        contains
            procedure :: get => child_get
        end type
    contains
        integer function child_get(self)
            class(child_t), intent(in) :: self
            child_get = self%tag
        end function

        integer function make_and_get() result(r)
            class(base_t), allocatable :: x
            allocate(child_t :: x)
            r = x%get()
        end function
    end template

    template tm_local {n}
        deferred integer, parameter :: n
    contains
        integer function alloc_local() result(r)
            type :: base_t
                integer :: a = 1
            end type
            type, extends(base_t) :: child_t
                integer :: b(n)
            end type
            class(base_t), allocatable :: x
            type(child_t), allocatable :: y
            allocate(child_t :: x)
            allocate(child_t :: y)
            y%b = 5
            r = x%a + y%a + sum(y%b)
        end function
    end template

    template tm_host {n}
        deferred integer, parameter :: n
    contains
        integer function alloc_host() result(r)
            class(host_base_t), allocatable :: x
            allocate(host_child_t :: x)
            r = x%get() + n
        end function
    end template

contains
    integer function host_base_get(self)
        class(host_base_t), intent(in) :: self
        host_base_get = self%a
    end function

    integer function host_child_get(self)
        class(host_child_t), intent(in) :: self
        host_child_get = self%a + self%b
    end function
end module

module template_allocate_01_user_m
    use template_allocate_01_m, only: tm_host
    implicit none
    integer, private :: host_child_t = 999
    instantiate tm_host {4}, only: alloc_host_4 => alloc_host
end module

program template_allocate_01
    use template_allocate_01_m, only: tm_struct, tm_local
    use template_allocate_01_user_m, only: alloc_host_4
    implicit none

    instantiate tm_struct {integer}, only: make_int => make_and_get
    instantiate tm_struct {real}, only: make_real => make_and_get
    instantiate tm_local {2}, only: local_2 => alloc_local
    instantiate tm_local {3}, only: local_3 => alloc_local

    if (make_int() /= 77) error stop
    if (make_real() /= 77) error stop
    if (local_2() /= 12) error stop
    if (local_3() /= 17) error stop
    if (alloc_host_4() /= 34) error stop
    print *, "ok"
end program
