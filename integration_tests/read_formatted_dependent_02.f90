! Formatted READ with subscripts, substring bounds and nested loops that use
! values read earlier in the same statement.
module read_formatted_dependent_02_m
    implicit none
    integer :: nm
contains
    integer function twice_nm()
        twice_nm = 2*nm
    end function
end module

program read_formatted_dependent_02
    use read_formatted_dependent_02_m
    implicit none
    type :: t
        integer :: n
        integer, allocatable :: a(:)
        integer, pointer :: p => null()
        integer, allocatable :: c
    end type
    type(t) :: o, q(2)
    integer :: i, j, k, m, n, u, a(3,3), l(3), v(5), w(4)
    integer, target :: tn
    integer, pointer :: pn
    integer, allocatable :: an
    character(8) :: c
    character(40) :: s

    ! Subscripts
    s = ' 2 7 4 8'
    v = 0
    read(s, '(4i2)') i, v(i), k, v(k)
    if (any(v /= [0, 7, 0, 8, 0])) error stop 1
    s = ' 5 2 3552233'
    v = 0
    read(s, '(8i2)') k, m, n, v(k), (v(i), i=m,n)
    if (any(v /= [0, 22, 33, 0, 55])) error stop 2
    ! An index array, read by the loop that uses it
    s = ' 3 9 1 8'
    v = 0
    read(s, '(4i2)') (l(i), v(l(i)), i=1,2)
    if (any(v /= [8, 0, 9, 0, 0])) error stop 3
    ! A whole array, then its elements as bounds and a subscript
    s = ' 2 4 1 7 8 9 6'
    v = 0
    read(s, '(7i2)') l, (v(i), i=l(1),l(2)), v(l(3))
    if (any(l /= [2, 4, 1]) .or. any(v /= [6, 7, 8, 9, 0])) error stop 4
    ! Substring bounds
    s = ' 3 5abc'
    c = '--------'
    read(s, '(2i2,a)') m, n, c(m:n)
    if (c /= '--abc---') error stop 5
    ! An item with the name of the loop variable
    n = 2
    s = ' 1 2 7'
    read(s, '(3i2)') (w(i), i=1,n), i
    if (any(w(:2) /= [1, 2]) .or. i /= 7) error stop 6

    ! Nested loops with bounds read before them, and inside the outer loop
    open(newunit=u, status='scratch')
    write(u, '(a)') ' 2 3 1 2 3 4 5 6'
    write(u, '(a)') ' 2 1 7 2 8 9'
    write(u, '(a)') ' 3 0 1 4'
    write(u, '(a)') ' 2 5 6'
    write(u, '(a)') '42'
    rewind(u)
    a = 0
    read(u, '(8i2)') n, m, ((a(i,j), i=1,n), j=1,m)
    if (any(a /= reshape([1, 2, 0, 3, 4, 0, 5, 6, 0], [3, 3]))) error stop 7
    if (i /= 3 .or. j /= 4) error stop 8
    a = 0
    read(u, '(8i2)') n, (l(j), (a(i,j), i=1,l(j)), j=1,n)
    if (any(a /= reshape([7, 0, 0, 8, 9, 0, 0, 0, 0], [3, 3]))) error stop 9
    ! ... with reversion inside the inner loop
    a = 0
    read(u, '(i2,3i2)') n, (l(j), (a(i,j), i=1,l(j)), j=1,n)
    if (any(l /= [0, 1, 2])) error stop 10
    if (any(a /= reshape([0, 0, 0, 4, 0, 0, 5, 6, 0], [3, 3]))) error stop 11
    read(u, '(i2)') k
    if (k /= 42) error stop 12
    close(u)

    ! Components, pointers, an allocatable, and a function that uses an item
    allocate(o%a(4))
    s = ' 3 1 2 3'
    o%a = 0
    read(s, '(4i2)') o%n, (o%a(i), i=1,o%n)
    if (any(o%a /= [1, 2, 3, 0])) error stop 13
    allocate(q(1)%a(1), q(2)%a(3))
    s = ' 2 1 2 3 4 5 6'
    k = 1
    m = 2
    a = 0
    read(s, '(7i2)') k, ((a(i,j), i=1,ubound(q(k)%a,1)), j=1,m)
    if (any(a /= reshape([1, 2, 3, 4, 5, 6, 0, 0, 0], [3, 3]))) error stop 14
    pn => tn
    s = ' 2 4 5'
    v = 0
    tn = 0
    read(s, '(3i2)') pn, (v(i), i=1,tn)
    if (any(v /= [4, 5, 0, 0, 0])) error stop 15
    v = 0
    tn = 0
    read(s, '(3i2)') tn, (v(i), i=1,pn)
    if (any(v /= [4, 5, 0, 0, 0])) error stop 16
    allocate(an)
    an = 0
    v = 0
    read(s, '(3i2)') an, (v(i), i=1,an)
    if (any(v /= [4, 5, 0, 0, 0])) error stop 17
    s = ' 2 1 2 3 4'
    a = 0
    read(s, '(5i2)') an, ((a(i,j), i=1,an), j=1,2)
    if (any(a(:2,:2) /= reshape([1, 2, 3, 4], [2, 2]))) error stop 20
    s = ' 3'
    read(s, '(i2)') an
    if (an /= 3) error stop 21
    s = ' 2 4 5'
    o%p => tn
    v = 0
    tn = 0
    read(s, '(3i2)') o%p, (v(i), i=1,tn)
    if (any(v /= [4, 5, 0, 0, 0])) error stop 18
    s = ' 1 4 5'
    v = 0
    nm = 0
    read(s, '(3i2)') nm, v(twice_nm()), v(twice_nm()+1)
    if (any(v /= [0, 4, 5, 0, 0])) error stop 19

    ! Allocatable and pointer components as start, end and increment, also of
    ! a loop that does not depend on another item
    allocate(o%c, q(2)%c)
    o%c = 2
    q(2)%c = 5
    s = ' 7 8'
    v = 0
    read(s, '(2i2)') (v(i), i=1,o%c)
    if (any(v /= [7, 8, 0, 0, 0])) error stop 22
    tn = 2
    v = 0
    read(s, '(2i2)') (v(i), i=o%p,q(2)%c,o%c)
    if (any(v /= [0, 7, 0, 8, 0]) .or. i /= 6) error stop 23
    open(newunit=u, status='scratch')
    write(u, '(a)') ' 7 8 9 6'
    write(u, '(a)') ' 3 4 5 6'
    write(u, '(a)') ' 2 1 2 3 4'
    rewind(u)
    a = 0
    read(u, '(4i2)') ((a(i,j), i=1,o%c), j=1,o%p)
    if (any(a(:2,:2) /= reshape([7, 8, 9, 6], [2, 2]))) error stop 24
    v = 0
    read(u, '(4i2)') o%c, (v(i), i=1,o%c)
    if (any(v /= [4, 5, 6, 0, 0])) error stop 25
    o%c = 0
    a = 0
    read(u, '(5i2)') o%p, ((a(i,j), i=1,tn), j=1,o%p)
    if (any(a(:2,:2) /= reshape([1, 2, 3, 4], [2, 2]))) error stop 26
    close(u)
    print *, "ok"
end program
