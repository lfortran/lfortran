! Mismatched arguments stay errors with --implicit-arg-casting if the procedure
! requires an explicit interface, or for a character dummy of assumed length
module implicit_argument_casting_storage_02_mod
    type :: header
        sequence
        integer :: n(2)
    end type
end module

subroutine iace_shape(d)
    integer :: d(:)
    print *, size(d)
end subroutine

subroutine iace_shape_derived(d)
    use implicit_argument_casting_storage_02_mod
    type(header) :: d(:)
    print *, size(d)
end subroutine

subroutine iace_value(k)
    integer, value :: k
    print *, k
end subroutine

subroutine iace_allocatable(k)
    integer, allocatable :: k(:)
    print *, allocated(k)
end subroutine

subroutine iace_optional(d, k)
    use implicit_argument_casting_storage_02_mod
    type(header) :: d
    integer, optional :: k
    print *, d%n, present(k)
end subroutine

subroutine iace_length(d, c)
    use implicit_argument_casting_storage_02_mod
    type(header) :: d
    character(*) :: c
    print *, d%n, len(c)
end subroutine

subroutine iace_numeric_shape(k)
    integer :: k(:)
    print *, size(k)
end subroutine

subroutine iace_numeric_value(k)
    integer, value :: k
    print *, k
end subroutine

subroutine iace_numeric_optional(a, k)
    integer :: a(4)
    integer, optional :: k
    print *, a, present(k)
end subroutine

program implicit_argument_casting_storage_02
    use implicit_argument_casting_storage_02_mod
    implicit none
    interface
        subroutine iace_interface(k)
            integer :: k
        end subroutine
    end interface
    type(header) :: h, a(3)
    integer :: k(4)
    real :: x(4)
    call iace_shape(a)
    call iace_shape_derived(k)
    call iace_value(h)
    call iace_allocatable(a)
    call iace_optional(k, k(1))
    call iace_length(k, k(1))
    call iace_numeric_shape(x)
    call iace_numeric_value(x(1))
    call iace_numeric_optional(x, k(1))
    call iace_interface(x(1))
    call iace_numeric_shape("abcd")
    call iace_character_length("abcd", "ab")
    call iace_character_elemental(["abcd", "efgh"])
    call iace_character_count("abcd")
    call iace_character_count("abcd", 1, 2)
end program

subroutine iace_character_length(a, c)
    integer :: a(*)
    character(*) :: c
    print *, a(1), len(c)
end subroutine

elemental subroutine iace_character_elemental(a)
    integer, intent(in) :: a
end subroutine

subroutine iace_character_count(a, n)
    integer :: n, a(*)
    print *, a(1:n)
end subroutine
