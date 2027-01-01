! Output implied DO loops with a run-time bound and items of different types,
! of which some are arrays or nested loops with a run-time bound. The whole
! output list is one data transfer.
module implied_do_mixed_items_01_m
    implicit none
    integer :: calls = 0
contains
    integer function next()
        calls = calls + 1
        next = calls
    end function

    function multiples(k) result(r)
        integer, intent(in) :: k
        integer(8) :: r(k)
        integer :: i
        calls = calls + 1
        do i = 1, k
            r(i) = 100*calls + i*k
        end do
    end function
end module

program implied_do_mixed_items_01
    use implied_do_mixed_items_01_m
    implicit none
    type :: point
        integer(1) :: i
        real(8) :: x
    end type
    type :: pair
        integer :: first, second
    end type
    integer(8) :: a(2, 3)
    integer :: k, j, n, m, u, ios, iv(3), i1, i2, i3
    integer(8) :: l1(2), l2(2)
    real :: r(3), r1, r2(3)
    real(8), allocatable :: b(:, :)
    complex :: z(2)
    logical(1) :: t(2)
    type(point) :: p(3)
    type(pair) :: q(2) = [pair(7, 8), pair(9, 10)]
    character(200) :: line, lines(2)
    character(4) :: w

    n = 3
    m = 2
    a = reshape([1_8, 2_8, 3_8, 4_8, 5_8, 6_8], [2, 3])
    r = [1.5, 2.5, 3.5]
    z = [(1.0, 2.0), (3.0, 4.0)]
    t = [.true., .false.]
    iv = [3, 1, 2]
    allocate (b(m, n))
    b = 0.25d0*a
    p = [point(1_1, 0.5d0), point(2_1, 1.5d0), point(3_1, 2.5d0)]

    ! Whole arrays, sections, expressions, vector subscripts
    write (line, '(*(g0,1x))') 'x', (k, r, k=1, m), 'y'
    if (line /= 'x 1 1.50000000 2.50000000 3.50000000 ' // &
        '2 1.50000000 2.50000000 3.50000000 y') error stop 1
    write (line, '(*(i0,a,2(1x,i0),2(1x,i0),:,"/"))') &
        (k, ' :', a(:, k), a(:, k)*2, k=1, n)
    if (line /= '1 : 1 2 2 4/2 : 3 4 6 8/3 : 5 6 10 12') error stop 2
    write (line, '(*(f4.1,3(1x,i0),"|"))') (r(k), a(1, iv), k=n, 1, -2)
    if (line /= ' 3.5 5 1 3| 1.5 5 1 3|') error stop 3
    write (line, '(*(i0,4(1x,f4.2),","))') (k, b(:, k:k + 1), k=1, n - 1)
    if (line /= '1 0.25 0.50 0.75 1.00,2 0.75 1.00 1.25 1.50,') error stop 4
    write (line, '(*(4f4.1,2l2,i2))') (z, t, k, k=1, m)
    if (line /= ' 1.0 2.0 3.0 4.0 T F 1 1.0 2.0 3.0 4.0 T F 2') error stop 5
    write (line, '(*(i0,2(1x,i0,1x,f3.1),";"))') (k, p(k:k + 1), k=1, m)
    if (line /= '1 1 0.5 2 1.5;2 2 1.5 3 2.5;') error stop 6
    write (line, '(*(i0,1x,f3.1,4(1x,i0),";"))') (p(k), q, k=1, m)
    if (line /= '1 0.5 7 8 9 10;2 1.5 7 8 9 10;') error stop 21
    write (line, '(*(i0,":",i0,1x))') (k, a(1:k - 1, k), k=1, n)
    if (line /= '1:2 3:3 5:6') error stop 7

    ! Nested loops, also with bounds that depend on the outer loop
    write (line, '(*(i0,1x))') (k, (a(j, k), real(j) > 9., j=1, 0), k=1, n)
    if (line /= '1 2 3') error stop 8
    write (line, '(*(g0,1x))') (k, (a(j, k), j=1, m), 'e', k=1, n)
    if (line /= '1 1 2 e 2 3 4 e 3 5 6 e') error stop 9
    write (line, '(*(g0,1x))') (k, (j, 'b', r(1:j)*2, j=k, 1, -1), k=1, n)
    if (line /= '1 1 b 3.00000000 2 2 b 3.00000000 5.00000000 1 b 3.00000000 ' // &
        '3 3 b 3.00000000 5.00000000 7.00000000 2 b 3.00000000 5.00000000 ' // &
        '1 b 3.00000000') error stop 10
    if (k /= n + 1 .or. j /= 0) error stop 11

    ! No iterations
    write (line, '(*(g0,1x))') 'a', (k, r, k=1, m - 2), (k, r, k=m, n, -1), 'b'
    if (line /= 'a b') error stop 12

    ! Format reversion, tabs and the records of an internal file
    write (lines, '(i2,t1,a,t10,2i3,:,a)') (k, '#', a(:, k), k=1, 1), &
        ('+', a(:, k), k=1, m - 2)
    if (lines(1) /= '#1         1  2') error stop 13
    write (lines, '(i2,2i3)') (int(k, 1), a(:, k), k=1, m)
    if (lines(1) /= ' 1  1  2' .or. lines(2) /= ' 2  3  4') error stop 14

    ! Functions are called once for each item, in order
    calls = 0
    write (line, '(*(g0,1x))') (next(), multiples(k), 'c', k=1, m)
    if (line /= '1 201 c 3 402 404 c') error stop 15
    if (calls /= 4) error stop 16

    ! List-directed output writes one record
    open (newunit=u, status='scratch')
    write (u, *) (k, a(:, k), r(k), r, k=1, n)
    write (u, '(i3,2i3)', advance='no') (k, a(:, k), k=1, 1)
    write (u, '(a,3i2)') ('e', iv, k=1, 1)
    rewind (u)
    read (u, *) i1, l1, r1, r2, i2, l2, r1, r2, i3
    if (i1 /= 1 .or. any(l1 /= [1, 2]) .or. i2 /= 2 .or. any(l2 /= [3, 4])) error stop 17
    if (r1 /= 2.5 .or. any(r2 /= r) .or. i3 /= 3) error stop 18
    read (u, '(a)') line
    if (line /= '  1  1  2e 3 1 2') error stop 19
    read (u, '(a)', iostat=ios) w
    if (ios == 0) error stop 20
    close (u)

    print *, 'x', (k, ' :', a(:, k), a(:, k)*2, k=1, n)
    print '(*(g0,1x))', (k, (j, r(j), j=1, k), k=1, n)
end program
