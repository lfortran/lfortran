! `(x)` as the passed object of a type-bound operator is a copy of `x`, also in
! an implied DO loop, where the reference is evaluated in a loop of its own.
module parenthesized_operand_04_mod
    implicit none
    type :: t
        integer :: n = 5
    contains
        procedure :: plus
        procedure, pass(b) :: minus
        procedure :: negate
        generic :: operator(+) => plus
        generic :: operator(-) => minus, negate
    end type
    type, extends(t) :: extended
        integer :: m = 1000
    contains
        procedure :: plus => plus_extended
    end type
    class(t), allocatable :: x
contains
    integer function plus(a, b) result(r)
        class(t), intent(in) :: a
        integer, intent(in) :: b
        x%n = 100 ! not the operand, if this is (x)
        r = a%n + b
        x%n = 5
    end function
    integer function plus_extended(a, b) result(r)
        class(extended), intent(in) :: a
        integer, intent(in) :: b
        x%n = 100
        r = a%n + a%m + b
        x%n = 5
    end function
    integer function minus(a, b) result(r)
        integer, intent(in) :: a
        class(t), intent(in) :: b
        x%n = 100
        r = a - b%n
        x%n = 5
    end function
    integer function negate(a) result(r)
        class(t), intent(in) :: a
        x%n = 100
        r = -a%n
        x%n = 5
    end function
    subroutine check(offset)
        integer, intent(in) :: offset
        integer :: a(3), i
        character(40) :: text
        do i = 1, 3
            a(i) = (x) + i
        end do
        if (any(a /= offset + [6, 7, 8])) error stop 1
        a = [((x) + i, i = 1, 3)]
        if (any(a /= offset + [6, 7, 8])) error stop 2
        a = [(i - (x), i = 1, 3)]
        if (any(a /= [-4, -3, -2])) error stop 3
        a = [(-(x) + i, i = 1, 3)]
        if (any(a /= [-4, -3, -2])) error stop 4
        if (sum([((x) + i, i = 1, 3)]) /= 21 + 3 * offset) error stop 5
        write(text, "(3i6)") ((x) + i, i = 1, 3)
        read(text, *) a
        if (any(a /= offset + [6, 7, 8])) error stop 6
        a = [(x + i, i = 1, 3)] ! this is x itself
        if (any(a /= offset + [101, 102, 103])) error stop 7
    end subroutine
end module

program parenthesized_operand_04
    use parenthesized_operand_04_mod
    implicit none
    allocate(t :: x)
    call check(0)
    deallocate(x)
    allocate(extended :: x)
    call check(1000)
end program
