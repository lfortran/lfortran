! Arrays with deferred lengths, allocated with a type-spec and a shape. Every
! element shares the length (3.3: the elements of an array have the same type
! parameters). One ALLOCATE statement allocates several objects with the same
! type-spec (9.7.1.1).
module pdt_len_43_m
    implicit none
    type :: row(n)
        integer, len :: n
        integer :: d(n)
        character(len=n) :: label
    end type
contains
    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function
end module

program pdt_len_43
    use pdt_len_43_m
    implicit none
    type(row(:)), allocatable :: a(:), b(:, :), c
    integer :: i, j, m

    m = rt(4)
    allocate(row(m) :: a(5))
    if (size(a) /= 5) error stop "size(a)"
    if (a(1)%n /= 4) error stop "a(1)%n"
    do i = 1, size(a)
        if (a(i)%n /= 4) error stop "a(i)%n"
        if (size(a(i)%d) /= 4) error stop "size(a(i)%d)"
        if (len(a(i)%label) /= 4) error stop "len(a(i)%label)"
        a(i)%d = [(10 * i + j, j = 1, 4)]
        a(i)%label = "abcd"
    end do
    if (a(3)%d(2) /= 32) error stop "a(3)%d(2)"
    if (sum(a(5)%d) /= 50 * 4 + 10) error stop "sum(a(5)%d)"
    if (any(a(2:4)%d(1) /= [21, 31, 41])) error stop "a(2:4)%d(1)"
    deallocate(a)

    ! Non-default bounds, rank 2, plus a scalar in the same statement
    allocate(row(n=rt(2)) :: a(0:2), b(2, 3), c)
    if (lbound(a, 1) /= 0 .or. ubound(a, 1) /= 2) error stop "bounds of a"
    if (a(0)%n /= 2 .or. b(2, 3)%n /= 2 .or. c%n /= 2) error stop "shared type-spec"
    if (any(shape(b) /= [2, 3])) error stop "shape(b)"
    do j = 1, 3
        do i = 1, 2
            if (b(i, j)%n /= 2) error stop "b(i,j)%n"
            if (size(b(i, j)%d) /= 2) error stop "size(b(i,j)%d)"
            b(i, j)%d = [i, j]
        end do
    end do
    if (any(b(2, :)%d(2) /= [1, 2, 3])) error stop "b(2,:)%d(2)"
    c%d = [7, 8]
    if (any(c%d /= [7, 8])) error stop "c%d"
    deallocate(a, b, c)

    ! A different length after deallocation
    allocate(row(1) :: a(3))
    if (a(2)%n /= 1 .or. size(a(1)%d) /= 1 .or. len(a(3)%label) /= 1) error stop "len 1"
    print *, "ok"
end program
