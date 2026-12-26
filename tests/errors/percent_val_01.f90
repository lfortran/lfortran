! `%VAL(arg)` is an actual argument of a procedure with an implicit interface,
! or corresponds to a dummy argument with the VALUE attribute.
module percent_val_01_mod
    interface generic
        module procedure by_reference, by_value
    end interface
contains
    subroutine by_reference(i)
        integer :: i
        i = 1
    end subroutine

    subroutine by_value(x)
        real, value :: x
        print *, x
    end subroutine
end module

subroutine explicit_interface()
    use percent_val_01_mod
    call by_reference(%val(3))  ! {Error}
    call by_value(%val(3.0))  ! Ok, a warning
    call generic(%val(3.0))  ! {Error}, not every specific has a VALUE dummy
end subroutine

subroutine intrinsic_argument(i)
    integer :: i
    print *, abs(%val(i))  ! {Error}
end subroutine

subroutine array_argument(a)
    integer :: a(3)
    external :: f
    call f(%val(a))  ! {Error}
end subroutine

subroutine character_argument(c)
    character :: c
    call f(%val(c))  ! {Error}
end subroutine

subroutine complex_argument(z)
    complex :: z
    call f(%val(z))  ! {Error}
end subroutine

subroutine array_reference(a, x)
    integer :: a(3), n
    type :: t
        integer :: c(3)
    end type
    type(t) :: x
    external :: f
    n = a(%val(2))  ! {Error}
    a(%val(2)) = 1  ! {Error}
    a = a(%val(2)) + 1  ! {Error}
    n = size(a(%val(1)))  ! {Error}
    n = x%c(%val(1))  ! {Error}
    call f(a(%val(2)))  ! {Error}
    print *, a(%val(2))  ! {Error}
end subroutine

subroutine allocate_shape()
    integer, allocatable :: b(:)
    allocate(b(%val(3)))  ! {Error}
end subroutine

subroutine external_definition(p)
    integer(8) :: p
    call external_subroutine(%val(p), 1.0)  ! {Error}, the type of the second one
    call external_subroutine(%val(p))  ! {Error}, the number
end subroutine

subroutine external_subroutine(a, n)
    integer :: a(*), n
    print *, a(1:n)
end subroutine

! What the definition of the external procedure needs is known here.
subroutine definition_needs_explicit_interface(p)
    integer(8) :: p
    integer :: a(3)
    integer, external :: external_function
    character(len=4), external :: name_of
    external :: optional_dummy, shape_dummy, value_dummy
    call optional_dummy(%val(p), 1)  ! {Error}
    call shape_dummy(%val(p), a)  ! {Error}
    call value_dummy(%val(p), 1)  ! {Error}
    call value_dummy(%val(p), %val(1))  ! Ok
    call value_dummy(%val(1.0), %val(1))  ! {Error}, a real address
    print *, external_function(%val(p), 1)  ! Ok
    print *, external_function(%val(p), 1, 2)  ! {Error}, the number
    print *, external_function(%val(p), 1.0)  ! Ok, declared EXTERNAL, so the type is not checked
    print *, name_of(%val(p), 'ab')  ! {Error}, a character result
end subroutine

subroutine optional_dummy(a, n)
    integer :: a(*)
    integer, optional :: n
    print *, a(1), present(n)
end subroutine

subroutine shape_dummy(a, b)
    integer :: a(*), b(:)
    print *, a(1), b
end subroutine

subroutine value_dummy(a, n)
    integer :: a(*)
    integer, value :: n
    print *, a(1:n)
end subroutine

integer function external_function(a, n)
    integer :: a(*), n
    external_function = a(n)
end function

character(len=4) function name_of(a, b)
    character(len=2) :: a, b
    name_of = a // b
end function

! The lengths of character dummies that receive an address follow the actuals.
subroutine character_lengths(p)
    integer(8) :: p
    integer, external :: letters
    call two_characters(%val(p), %val(p), %val(3_8), %val(4_8))  ! Ok
    call two_characters(%val(p), %val(p), %val(3_8))  ! {Error}, one length is missing
    call two_characters(%val(p), %val(p), %val(3_8), %val(4_8), %val(5_8))  ! {Error}, one too many
    call two_characters(%val(p), 'ab', %val(3_8), %val(4_8))  ! {Error}, only one address
    call two_characters(%val(p), %val(p), 3_8, 4_8)  ! {Error}, not passed by value
    call two_characters(%val(p), %val(p))  ! {Error}, no length
    call two_characters(%val(p), 'ab', %val(3_8))  ! Ok
    call two_characters('ab', %val(p), %val(3_8))  ! {Error}, an ordinary argument before the address
    call two_characters(%val(p), 'ab', %val(3))  ! Ok, converted to integer(8)
    call two_characters(%val(p), 'ab', %val(3.0))  ! {Error}, not an integer
    call two_characters(%val(p), 'ab', %val(.true.))  ! {Error}, not an integer
    call constant_length(%val(p), 1)  ! Ok, the length is not needed
    call constant_length_first(%val(p), 'ab')  ! {Error}, 'b' would get no length
    print *, letters(%val(p), 1, %val(3_8))  ! Ok
    print *, letters(%val(p), 1)  ! {Error}, no length
    print *, letters(%val(p), 1, %val(3_8), %val(3_8))  ! {Error}, one too many
end subroutine

subroutine two_characters(a, b)
    character(len=*) :: a, b
    print *, a, b
end subroutine

subroutine constant_length(a, n)
    character(len=3) :: a
    integer :: n
    print *, a, n
end subroutine

subroutine constant_length_first(a, b)
    character(len=3) :: a
    character(len=*) :: b
    print *, a, b
end subroutine

integer function letters(a, n)
    character(len=*) :: a
    integer :: n
    letters = len(a) + n
end function
