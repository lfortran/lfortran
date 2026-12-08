! Private components are accessible within the module that defines their
! type, including its procedures, type-bound procedures and submodules;
! public components are accessible everywhere (#16146).
module derived_types_private_component_01_m
    implicit none
    private
    public :: counter_t, pair_t, base_t, make_counter, counter_total, bump

    ! The module default `private` does not apply to components.
    type :: pair_t
        integer :: a = 1
        integer :: b = 2
    end type

    type :: counter_t
        private
        integer :: n = 0
        integer, public :: label = 0
        integer :: hist(3) = 0
    contains
        procedure :: get
        procedure :: add
    end type

    type :: base_t
        integer :: x = 10
        integer, private :: secret = 20
    end type

    interface
        module subroutine bump(c, k)
            type(counter_t), intent(inout) :: c
            integer, intent(in) :: k
        end subroutine
    end interface

contains

    function make_counter(n) result(c)
        integer, intent(in) :: n
        type(counter_t) :: c
        c%n = n
        c%hist(1) = n
    end function

    integer function counter_total(c, b)
        type(counter_t), intent(in) :: c
        type(base_t), intent(in) :: b
        counter_total = c%n + sum(c%hist) + b%secret
    end function

    integer function get(self)
        class(counter_t), intent(in) :: self
        get = self%n
    end function

    subroutine add(self, k)
        class(counter_t), intent(inout) :: self
        integer, intent(in) :: k
        self%n = self%n + k
        self%hist(2) = k
    end subroutine

end module

submodule (derived_types_private_component_01_m) derived_types_private_component_01_s
    implicit none
contains
    module subroutine bump(c, k)
        type(counter_t), intent(inout) :: c
        integer, intent(in) :: k
        c%n = c%n + k
        c%hist(3) = c%hist(3) + 1
    end subroutine
end submodule

module derived_types_private_component_01_ext
    use derived_types_private_component_01_m, only: base_t
    implicit none
    private
    public :: child_t

    type, extends(base_t) :: child_t
        integer :: y = 30
    end type
end module

program derived_types_private_component_01
    use derived_types_private_component_01_m
    use derived_types_private_component_01_ext
    implicit none
    type(counter_t) :: c
    type(pair_t) :: p
    type(child_t) :: ch

    p%a = 5
    if (p%a + p%b /= 7) error stop

    c = make_counter(3)
    c%label = 42
    if (c%label /= 42) error stop
    if (c%get() /= 3) error stop
    call c%add(4)
    if (c%get() /= 7) error stop
    call bump(c, 2)
    if (c%get() /= 9) error stop

    ch%x = 11
    ch%y = ch%y + ch%x
    if (ch%base_t%x /= 11) error stop
    if (ch%y /= 41) error stop

    ! n = 9, hist = [3, 4, 1], secret = 20
    if (counter_total(c, ch%base_t) /= 37) error stop
    print *, "ok"
end program
