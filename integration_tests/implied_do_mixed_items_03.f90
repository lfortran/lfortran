! Items of an output implied DO loop that are arrays of rank 2 or more, or
! array results of functions, which are called once for each item.
module implied_do_mixed_items_03_m
    implicit none
    integer :: calls = 0
contains
    function row(k) result(r)
        integer, intent(in) :: k
        integer :: r(k)
        calls = calls + 1
        r = 10*calls + k
    end function

    integer function next(k)
        integer, intent(in) :: k
        calls = calls + 1
        next = 10*calls + k
    end function

    pure integer function twice(k)
        integer, intent(in) :: k
        twice = 2*k
    end function

    function table(k) result(r)
        integer, intent(in) :: k
        integer :: r(2, k)
        integer :: i
        calls = calls + 1
        do i = 1, k
            r(:, i) = [10*calls + i, -i]
        end do
    end function
end module

program implied_do_mixed_items_03
    use implied_do_mixed_items_03_m
    implicit none
    integer :: b(2, 2), c(2, 1, 2), i, j, k, n
    real(8) :: x(2, 3)
    character(2) :: s(2, 2)
    character(100) :: line

    n = 2
    b = reshape([1, 2, 3, 4], [2, 2])
    c = reshape(b, [2, 1, 2])
    x = 0.5d0
    x(2, :) = [1.0d0, 2.0d0, 3.0d0]
    s = reshape(['ab', 'cd', 'ef', 'gh'], [2, 2])

    ! Bounds that are constants
    write (line, '(*(i0,1x))') (b + i, i=1, 2)
    if (line /= '2 3 4 5 3 4 5 6') error stop 1
    write (line, '(*(i0,1x))') (c*i, i=1, 2)
    if (line /= '1 2 3 4 2 4 6 8') error stop 2

    ! Bounds that are known at run time
    write (line, '(*(i0,1x))') (b + i, i=1, n)
    if (line /= '2 3 4 5 3 4 5 6') error stop 3
    write (line, '(*(f3.1,1x))') (x(:, i:i + 1), i=n, 1, -1)
    if (line /= '0.5 2.0 0.5 3.0 0.5 1.0 0.5 2.0') error stop 4
    write (line, '(*(a,1x))') (s(:, 1:i), i=1, n)
    if (line /= 'ab cd ab cd ef gh') error stop 5
    write (line, '(*(i0,1x))') ((b(1:j, :), j=1, i), i=1, n)
    if (line /= '1 3 1 3 1 2 3 4') error stop 6
    write (line, '(*(i0,1x))') 7, (b, i=1, n - 2), 8
    if (line /= '7 8') error stop 7

    ! Functions
    write (line, '(*(i0,1x))') (row(i), i=1, n)
    if (line /= '11 22 22') error stop 8
    if (calls /= 2) error stop 9
    write (line, '(*(i0,1x))') (table(i), i=1, n)
    if (line /= '31 -1 41 -1 42 -2') error stop 10
    if (calls /= 4) error stop 11

    ! Array constructors with an implied DO loop that calls a function
    calls = 0
    write (line, '(*(i0,1x))') ([(next(j), j=1, 2)], i=1, 3)
    if (line /= '11 22 31 42 51 62') error stop 12
    if (calls /= 6) error stop 13
    write (line, '(*(i0,1x))') (i, [(twice(j), j=1, i)], i=1, 3)
    if (line /= '1 2 2 2 4 3 2 4 6') error stop 14
    write (line, '(*(i0,1x))') (([b(1:k, 1), (twice(j), j=1, i)], k=1, 2), i=1, 2)
    if (line /= '1 2 1 2 2 1 2 4 1 2 2 4') error stop 15
    write (line, '(*(g0,1x))') (0.5, 2*[(twice(j), j=1, i)], i=1, 2)
    if (line /= '0.500000000 4 0.500000000 4 8') error stop 16

    print *, (b + i, i=1, n)
end program
