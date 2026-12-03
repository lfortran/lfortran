! Type-bound calls on polymorphic objects whose binding has pass(arg) on a
! dummy argument that is not the first one. The object goes to that dummy
! and the other actual arguments keep their positions.

module type_bound_pass_01_mod
    implicit none

    type :: t
        integer :: n = 0
    contains
        procedure, pass(this) :: add
        procedure, pass(b) :: f
        procedure, pass(this) :: g
    end type

    type, extends(t) :: child_t
    contains
        procedure, pass(b) :: f => f_child
    end type

contains

    subroutine add(k, this)
        integer, intent(in) :: k
        class(t), intent(inout) :: this
        this%n = this%n + k
    end subroutine

    integer function f(a, b)
        integer, intent(in) :: a
        class(t), intent(in) :: b
        f = a + b%n
    end function

    integer function f_child(a, b)
        integer, intent(in) :: a
        class(child_t), intent(in) :: b
        f_child = a + b%n + 1000
    end function

    integer function g(a, b, this)
        integer, intent(in) :: a, b
        class(t), intent(in) :: this
        g = 100*a + 10*b + this%n
    end function

end module

program type_bound_pass_01
    use type_bound_pass_01_mod
    implicit none
    type(t) :: x
    class(t), allocatable :: a, c
    class(t), pointer :: p
    type(t), target :: tgt

    x%n = 1
    call x%add(5)
    if (x%n /= 6) error stop 1

    allocate(a)
    a%n = 1
    call a%add(5)
    if (a%n /= 6) error stop 2
    if (a%f(5) /= 11) error stop 3
    if (a%g(1, 2) /= 126) error stop 4

    tgt%n = 1
    p => tgt
    call p%add(5)
    if (tgt%n /= 6) error stop 5
    if (p%f(3) /= 9) error stop 6

    ! The binding of the dynamic type gets the object as its pass(b) dummy
    allocate(c, source=child_t(1))
    if (c%f(5) /= 1006) error stop 7
    call c%add(2)
    if (c%n /= 3) error stop 8
    print *, "ok"
end program
