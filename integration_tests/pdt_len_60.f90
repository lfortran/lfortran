! x = f(x) where the function result's length comes from its argument, for an
! automatic (nonallocatable) x and for an allocatable x with a nondeferred
! length: the lengths agree, so no reallocation happens (10.2.1.2 (10),
! 10.2.1.3), and the right side is evaluated before x is defined. An
! unallocated allocatable with a nondeferred length is allocated by assignment
! with its declared length.
module pdt_len_60_m
    implicit none
    type :: ring(n)
        integer, len :: n
        integer :: v(n)
    end type
contains
    function rotate(x) result(y)
        type(ring(*)), intent(in) :: x
        type(ring(x%n)) :: y
        y%v = cshift(x%v, 1)
    end function

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    subroutine automatic(m)
        integer, intent(in) :: m
        type(ring(m)) :: x
        integer :: i
        x%v = [(i, i = 1, m)]
        x = rotate(x)
        if (x%n /= m) error stop "automatic x%n"
        if (x%v(1) /= 2 .or. x%v(m) /= 1) error stop "automatic x = rotate(x)"
        x = rotate(rotate(x))
        if (x%v(1) /= 4 .or. x%v(m) /= 3) error stop "automatic x = rotate(rotate(x))"
    end subroutine
end module

program pdt_len_60
    use pdt_len_60_m
    implicit none
    type(ring(4)), allocatable :: a
    type(ring(4)) :: b

    call automatic(rt(5))
    call automatic(rt(9))

    b%v = [1, 2, 3, 4]
    if (allocated(a)) error stop "a allocated"
    a = b
    if (.not. allocated(a)) error stop "a not allocated by assignment"
    if (a%n /= 4 .or. any(a%v /= [1, 2, 3, 4])) error stop "a = b"
    a = rotate(a)
    if (any(a%v /= [2, 3, 4, 1])) error stop "a = rotate(a)"
    b = rotate(b)
    if (any(b%v /= a%v)) error stop "b = rotate(b)"
    print *, "ok"
end program
