! Deferred (:) length type parameters of allocatable scalars, in positional
! and keyword (n=:) form. The values come from ALLOCATE with a type-spec given
! by a constant, a variable and a keyword (7.2, 9.7.1.1). A type-spec value is
! captured at allocation: later changes to the variable used in it have no
! effect (9.7.1.1). Deallocate, then allocate again with a different length.
module pdt_len_41_m
    implicit none
    type :: vec(n)
        integer, len :: n
        real :: x(n)
        integer :: tag
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_41
    use pdt_len_41_m
    implicit none
    type(vec(:)), allocatable :: a
    type(vec(n=:)), allocatable :: b
    integer :: m, i

    if (allocated(a)) error stop "a allocated at start"
    if (allocated(b)) error stop "b allocated at start"

    allocate(vec(3) :: a)
    if (.not. allocated(a)) error stop "a not allocated"
    if (a%n /= 3) error stop "a%n /= 3"
    if (size(a%x) /= 3) error stop "size(a%x) /= 3"
    a%x = [(real(i), i = 1, 3)]
    a%tag = 7
    if (any(a%x /= [1.0, 2.0, 3.0])) error stop "a%x values"

    m = rt(5)
    allocate(vec(n=m) :: b)
    if (b%n /= 5) error stop "b%n /= 5"
    if (size(b%x) /= 5) error stop "size(b%x) /= 5"
    if (ubound(b%x, 1) /= 5) error stop "ubound(b%x)"
    ! The length is fixed when the ALLOCATE statement is executed
    m = 11
    if (b%n /= 5) error stop "b%n changed with m"
    if (size(b%x) /= 5) error stop "size(b%x) changed with m"
    b%x = 2.5
    if (any(b%x /= 2.5)) error stop "b%x values"

    deallocate(a)
    if (allocated(a)) error stop "a still allocated"
    allocate(vec(m) :: a)
    if (a%n /= 11) error stop "a%n /= 11 after reallocation"
    if (size(a%x) /= 11) error stop "size(a%x) /= 11 after reallocation"
    a%x = 1.0
    if (sum(a%x) /= 11.0) error stop "sum(a%x)"

    deallocate(b)
    allocate(vec(n=rt(1)) :: b)
    if (b%n /= 1) error stop "b%n /= 1"
    if (size(b%x) /= 1) error stop "size(b%x) /= 1"

    deallocate(a, b)
    if (allocated(a) .or. allocated(b)) error stop "not deallocated"
    print *, "ok"
end program
