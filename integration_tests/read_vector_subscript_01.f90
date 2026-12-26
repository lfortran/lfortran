module read_vector_subscript_01_mod
    implicit none
contains

    function pair(k) result(r)
        integer, intent(in) :: k
        integer :: r(2)
        r = [k, 1]
    end function

    function down(n) result(r)
        integer, intent(in) :: n
        integer :: r(n - 1), i
        r = [(n - i, i=1, n - 1)]
    end function

end module

program read_vector_subscript_01
    ! READ into array elements selected by a vector subscript that is an
    ! expression
    use read_vector_subscript_01_mod
    implicit none
    character(len=20) :: s
    integer :: a(4), idx(2), m(2, 3), i, n, u, e1, e2
    equivalence (e1, e2)
    real, allocatable :: x(:)

    s = "1 2 3 4"
    n = 4
    idx = [4, 2]

    ! An implied DO, constants, variables, an operation and a function
    allocate(x(n))
    x = 0
    read(s, *) x([(i, i=size(x), 1, -1)])
    if (any(abs(x - [4, 3, 2, 1]) > 1e-6)) error stop 1
    a = 0
    read(s, *) a([4, 2])
    if (any(a /= [0, 2, 0, 1])) error stop 2
    a = 0
    read(s, *) a([n - 1, idx(2), 1])
    if (any(a /= [3, 2, 1, 0])) error stop 3
    a = 0
    read(s, *) a(idx - 1)
    if (any(a /= [2, 0, 1, 0])) error stop 4
    a = 0
    read(s, *) a(later(idx(2:2))), i
    if (any(a /= [0, 0, 1, 0]) .or. i /= 2) error stop 5

    ! A section with more than one vector subscript, and a format
    m = 0
    read(s, "(4i2)") m([2, 1], [n - 1, 1])
    if (any(m /= reshape([4, 3, 0, 0, 2, 1], [2, 3]))) error stop 6
    m = 0
    read(s, *) i, m(2, [(n - i, i=1, 3)])
    if (i /= 1) error stop 7
    if (any(m /= reshape([0, 4, 0, 3, 0, 2], [2, 3]))) error stop 8

    ! An external unit, one statement carried out several times
    open(newunit=u, status="scratch", action="readwrite")
    do i = 1, 3
        write(u, *) 10*i, 10*i + 1
    end do
    rewind(u)
    do i = 1, 3
        a = 0
        read(u, *) a([i + 1, i])
        if (a(i + 1) /= 10*i .or. a(i) /= 10*i + 1) error stop 9
        if (sum(a) /= 20*i + 1) error stop 10
    end do
    close(u)

    ! Functions with a result of explicit shape, also after other items
    a = 0
    read(s, *) a(pair(3))
    if (any(a /= [2, 0, 1, 0])) error stop 11
    a = 0
    read(s, *) a(down(n))
    if (any(a /= [3, 2, 1, 0])) error stop 12
    a = 0
    read(s, *) i, a(pair(4))
    if (i /= 1 .or. any(a /= [3, 0, 0, 2])) error stop 13
    a = 0
    read(s, *) a([2, pair(4)]), i
    if (any(a /= [3, 1, 0, 2]) .or. i /= 4) error stop 14
    m = 0
    read(s, *) m(1, pair(2)), m(2, down(3))
    if (any(m /= reshape([2, 4, 1, 3, 0, 0], [2, 3]))) error stop 15

    ! An earlier item may be another name for the subscript, which must not
    ! be evaluated with its value before the statement then
    a = 0
    n = 2
    associate (h => n)
        read(s, *) h, a([n + 2, 3])
    end associate
    if (n /= 1 .or. a(4) /= 0) error stop 16
    a = 0
    e1 = 2
    read(s, *) e1, a([e2 + 2, 2])
    if (e1 /= 1 .or. a(4) /= 0) error stop 17

contains

    pure function later(v) result(r)
        integer, intent(in) :: v(:)
        integer :: r(size(v))
        r = v + 1
    end function

end program
