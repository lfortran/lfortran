program read_135
    ! READ with an implied-do of constant bounds whose items use the loop
    ! variable inside a subscript expression, not only as a plain subscript
    ! (#19485). The loop variable has its final value after the READ.
    implicit none
    type :: t
        integer :: x
    end type
    type :: pt
        integer :: x, y
    end type
    type(t) :: b(3)
    type(pt) :: tp(3, 3)
    integer :: a(5), m(2, 2), m3(3, 3), i, j, n, u, k
    integer, target :: m3t(3, 3)
    integer, pointer :: pm(:, :)
    integer, parameter :: p(3) = [3, 1, 2]
    integer :: idx(3)
    character(24) :: s

    idx = [3, 1, 2]
    s = "1 2 3"
    a = 0
    i = -7
    read(s, *) (a(idx(i)), i = 1, 3)
    if (any(a /= [2, 3, 1, 0, 0])) error stop 1
    if (i /= 4) error stop 2

    a = 0
    read(s, *) (a(p(i)), i = 1, 3)
    if (any(a /= [2, 3, 1, 0, 0])) error stop 3

    s = "4 5"
    a = 0
    i = -7
    read(s, *) (a(i + 1), i = 1, 2)
    if (any(a /= [0, 4, 5, 0, 0])) error stop 4
    if (i /= 3) error stop 5

    s = "6 7"
    b%x = 0
    read(s, *) (b(4 - i)%x, i = 1, 2)
    if (any(b%x /= [0, 7, 6])) error stop 6

    s = "1 2 3"
    m = 0
    j = -7
    read(s, *) ((m(i, j), j = 1, i), i = 1, 2)
    if (any(m /= reshape([1, 2, 0, 3], [2, 2]))) error stop 7
    if (i /= 3 .or. j /= 3) error stop 8

    s = " 11 12"
    a = 0
    read(s, '(2i3)') (a(idx(i) + 1), i = 1, 2)
    if (any(a /= [0, 12, 0, 11, 0])) error stop 9
    if (i /= 3) error stop 10

    a = 0
    read(s, '(2i3)') (a(i), a(2*i + 1), i = 1, 1)
    if (any(a /= [11, 0, 12, 0, 0])) error stop 11

    ! Formatted READ with a nested loop whose inner bounds are known only at
    ! run time, or depend on the outer variable
    n = 2
    s = " 1 2 3 4"
    m3 = 0
    read(s, '(4i2)') ((m3(idx(i), j), j = 1, n), i = 1, 2)
    if (any(m3 /= reshape([3, 0, 1, 4, 0, 2, 0, 0, 0], [3, 3]))) error stop 12
    if (i /= 3 .or. j /= 3) error stop 13

    m3 = 0
    read(s, '(4i2)') ((m3(i + 1, j), j = 1, n), i = 1, 2)
    if (any(m3 /= reshape([0, 1, 3, 0, 2, 4, 0, 0, 0], [3, 3]))) error stop 14

    m3 = 0
    read(s, '(4i2)') ((m3(i, j), j = 1, n), i = 1, 2)
    if (any(m3 /= reshape([1, 3, 0, 2, 4, 0, 0, 0, 0], [3, 3]))) error stop 15

    s = " 1 2 3 4 5"
    m3 = 0
    read(s, '(5i2)') ((m3(i, j), j = 1, i + 1), i = 1, 2)
    if (any(m3 /= reshape([1, 3, 0, 2, 4, 0, 0, 5, 0], [3, 3]))) error stop 16
    if (i /= 3 .or. j /= 4) error stop 17

    m3 = 0
    read(s, *) ((m3(i, j), j = 1, i + 1), i = 1, 2)
    if (any(m3 /= reshape([1, 3, 0, 2, 4, 0, 0, 5, 0], [3, 3]))) error stop 18
    if (i /= 3 .or. j /= 4) error stop 19

    ! The same from an external file, which then continues with the next
    ! record
    open(newunit=u, file='read_135.dat', status='replace')
    write(u, '(a)') ' 1 2 3 4 5'
    write(u, '(a)') ' 6'
    rewind(u)
    m3 = 0
    read(u, '(4i2)') ((m3(idx(i), j), j = 1, n), i = 1, 2)
    read(u, '(i2)') k
    close(u, status='delete')
    if (any(m3 /= reshape([3, 0, 1, 4, 0, 2, 0, 0, 0], [3, 3]))) error stop 20
    if (k /= 6) error stop 21

    ! The same through a pointer array, and into derived-type items
    s = " 1 2 3 4 5 6"
    pm => m3t
    pm = 0
    read(s, '(6i2)') ((pm(i, j), j = 1, n), i = 1, 3)
    if (any(m3t /= reshape([1, 3, 5, 2, 4, 6, 0, 0, 0], [3, 3]))) error stop 22
    if (i /= 4 .or. j /= 3) error stop 23

    s = " 1 2 3 4 5 6 7 8 9 1 2 3"
    tp = pt(0, 0)
    read(s, '(12i2)') ((tp(i, j), j = 1, n), i = 1, 3)
    if (any(tp%x /= reshape([1, 5, 9, 3, 7, 2, 0, 0, 0], [3, 3]))) error stop 24
    if (any(tp%y /= reshape([2, 6, 1, 4, 8, 3, 0, 0, 0], [3, 3]))) error stop 25
    print *, "ok"
end program
