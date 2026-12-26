! The size of an array item of an implied DO can depend on the DO variable.
module implied_do_item_size_01_mod
    implicit none
    type :: t
        integer, allocatable :: v(:)
    end type
contains
    pure function copies(n) result(r)
        integer, intent(in) :: n
        integer :: r(n)
        r = n
    end function

    pure function series(n) result(r)
        integer, intent(in) :: n
        integer, allocatable :: r(:)
        integer :: j
        allocate(r(n))
        do j = 1, n
            r(j) = 10*n + j
        end do
    end function

    pure function chars(s) result(r)
        character(*), intent(in) :: s
        character(1) :: r(len(s))
        integer :: j
        do j = 1, len(s)
            r(j) = s(j:j)
        end do
    end function

    subroutine check(actual, expected)
        integer, intent(in) :: actual(:), expected(:)
        if (size(actual) /= size(expected)) error stop "size"
        if (any(actual /= expected)) error stop "value"
    end subroutine
end module

program implied_do_item_size_01
    use implied_do_item_size_01_mod
    implicit none
    integer :: a(3) = [10, 20, 30], first(3) = [1, 3, 4], i, j
    integer, allocatable :: b(:)
    character(3) :: c(2) = ["a  ", "bcd"]
    character(1), allocatable :: d(:)
    character(60) :: line
    type(t) :: x(3)

    x(1)%v = [1]
    x(2)%v = [2, 2]
    x(3)%v = [3, 3, 3]

    ! Output lists
    write(line, "(*(i3))") (a(i:), i = 1, 3)
    if (line /= " 10 20 30 20 30 30") error stop 1
    write(line, "(*(i3))") (a(1:i), i = 1, 3)
    if (line /= " 10 10 20 10 20 30") error stop 2
    write(line, "(*(i3))") (a(i:), i = 3, 1, -1)
    if (line /= " 30 20 30 10 20 30") error stop 3
    write(line, "(*(i3))") (x(i)%v, i = 1, 3)
    if (line /= "  1  2  2  3  3  3") error stop 4
    write(line, "(*(i3))") (i, x(i)%v, i = 1, 3)
    if (line /= "  1  1  2  2  2  3  3  3  3") error stop 5
    write(line, "(*(i3))") ((x(j)%v, j = 1, i), i = 1, 3)
    if (line /= "  1  1  2  2  1  2  2  3  3  3") error stop 6
    write(line, "(*(i3))") (copies(i), i = 1, 3)
    if (line /= "  1  2  2  3  3  3") error stop 7

    ! Array constructors
    b = [(a(i:3), i = 1, 5)]
    call check(b, [10, 20, 30, 20, 30, 30])
    b = [(a(first(i):first(i+1)-1), i = 1, 2)]
    call check(b, [10, 20, 30])
    b = [(a(i:1:-1), i = 0, 3)]
    call check(b, [10, 20, 10, 30, 20, 10])
    b = [(x(i)%v, i, x(i)%v(1), i = 1, 3)]
    call check(b, [1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 3])
    b = [((j, j = 1, 2), a(i:), i = 1, 3)]
    call check(b, [1, 2, 10, 20, 30, 1, 2, 20, 30, 1, 2, 30])
    b = [((a(j:i), j = 1, i), i = 1, 3)]
    call check(b, [10, 10, 20, 20, 10, 20, 30, 20, 30, 30])
    b = [((j, j = 1, 2), copies(i), i = 1, 3)]
    call check(b, [1, 2, 1, 1, 2, 2, 2, 1, 2, 3, 3, 3])
    b = [(series(i), i = 1, 3)]
    call check(b, [11, 21, 22, 31, 32, 33])
    b = [(copies(i), i = -1, 2)]
    call check(b, [1, 2, 2])
    b = [(a(i:), i = 2, 1)]
    if (size(b) /= 0) error stop 8
    call check([(-x(i)%v, i = 1, 3)], [-1, -2, -2, -3, -3, -3])
    d = [(chars(trim(c(i))), i = 1, 2)]
    if (size(d) /= 4) error stop 9
    if (any(d /= ["a", "b", "c", "d"])) error stop 10
end program
