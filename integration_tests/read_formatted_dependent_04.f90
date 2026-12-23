! Formatted READ of an array section whose bounds or subscripts use values read
! earlier in the same statement.
module read_formatted_dependent_04_m
    implicit none
    integer :: nm, calls
contains
    integer function counted(k)
        integer, intent(in) :: k
        calls = calls + 1
        counted = k
    end function

    pure integer function twice_nm()
        twice_nm = 2*nm
    end function
end module

program read_formatted_dependent_04
    use read_formatted_dependent_04_m
    implicit none
    type :: t
        integer :: n = 0
        integer :: m(3) = 0
        real(8), allocatable :: x(:)
        integer, allocatable :: k
    end type
    type(t) :: o
    integer :: u, n, m, k, ios, sz, a(6), b(3,3), l(2)
    integer, allocatable :: c(:)
    integer, pointer :: p(:)
    integer, target :: tg(0:3)
    character(3) :: w(3)
    character(40) :: s
    logical :: g(3)
    complex :: z(3)
    integer, save :: big(20000,2)
    character(20002), save :: text

    open(newunit=u, status='scratch')
    write(u, '(a)') ' 2 3 7 9'
    write(u, '(a)') ' 3 1 2'
    write(u, '(a)') ' 3 4'
    write(u, '(a)') ' 5'
    write(u, '(a)') ' 3 1 2 3 8'
    rewind(u)
    n = 1
    a = 0
    read(u, '(3i2)') n, a(1:n)
    if (n /= 2 .or. any(a /= [3, 7, 0, 0, 0, 0])) error stop 1
    ! With reversion inside the section, and an item after it
    n = 0
    a = 0
    read(u, '(3i2)') n, a(:n), k
    if (any(a /= [1, 2, 3, 0, 0, 0]) .or. k /= 4) error stop 2
    read(u, '(i2)') k
    if (k /= 5) error stop 3
    n = 1
    a = 0
    read(u, '(5i2)', advance='no', size=sz, iostat=ios) n, a(1:n)
    if (ios /= 0 .or. sz /= 8) error stop 4
    if (any(a /= [1, 2, 3, 0, 0, 0])) error stop 5
    read(u, '(i2)') k
    if (k /= 8) error stop 6
    close(u)

    ! Both bounds, a lower bound, a stride and an empty section
    l = 1
    a = 0
    s = ' 2 3 7 8'
    read(s, '(4i2)') l, a(l(1):l(2))
    if (any(a /= [0, 7, 8, 0, 0, 0])) error stop 7
    n = 1
    a = 0
    s = ' 5 7 8'
    read(s, '(3i2)') n, a(n:)
    if (any(a /= [0, 0, 0, 0, 7, 8])) error stop 8
    n = 1
    a = 0
    read(s, '(4i2)') n, a(1:n:4)
    if (any(a /= [7, 0, 0, 0, 8, 0])) error stop 9
    a = 0
    n = 3
    s = ' 0 7'
    read(s, '(2i2)') n, a(1:n), k
    if (n /= 0 .or. any(a /= 0) .or. k /= 7) error stop 10

    ! Rank 2, with a subscript in the other dimension
    n = 1
    m = 1
    b = 0
    s = ' 2 3 1 2 3 4 5 6'
    read(s, '(8i2)') n, m, b(1:n,1:m)
    if (any(b /= reshape([1, 2, 0, 3, 4, 0, 5, 6, 0], [3, 3]))) error stop 11
    n = 1
    b = 0
    s = ' 2 7 8 9'
    read(s, '(4i2)') n, b(:,n)
    if (any(b(:,2) /= [7, 8, 9]) .or. any(b(:,1) /= 0)) error stop 12
    n = 1
    b = 0
    read(s, '(4i2)') n, b(n,:)
    if (any(b(2,:) /= [7, 8, 9]) .or. any(b(1,:) /= 0)) error stop 13

    ! Allocatable, pointer, component, character and logical arrays
    allocate(c(-1:3), o%x(4), o%k)
    c = 0
    n = -1
    s = ' 1 7 8 9'
    read(s, '(4i2)') n, c(:n)
    if (any(c /= [7, 8, 9, 0, 0])) error stop 14
    p => tg
    tg = 0
    n = 1
    s = ' 2 7 8'
    read(s, '(3i2)') n, p(1:n)
    if (any(tg /= [0, 7, 8, 0])) error stop 15
    o%x = 0
    s = ' 21.52.5'
    read(s, '(i2,4f3.1)') o%n, o%x(1:o%n)
    if (any(o%x /= [1.5d0, 2.5d0, 0.d0, 0.d0])) error stop 16
    o%x = 0
    o%k = 1
    read(s, '(i2,4f3.1)') o%k, o%x(1:o%k)
    if (any(o%x /= [1.5d0, 2.5d0, 0.d0, 0.d0])) error stop 17
    w = '---'
    n = 1
    s = ' 2abcdefT'
    read(s, '(i2,2a3,l1)') n, w(1:n), g(n:n)
    if (any(w /= ['abc', 'def', '---']) .or. .not. g(2)) error stop 18

    ! A pure function that uses an item
    a = 0
    nm = 0
    s = ' 1 7 8'
    read(s, '(3i2)') nm, a(1:twice_nm())
    if (any(a /= [7, 8, 0, 0, 0, 0])) error stop 19

    ! A section that another section locates
    a = 0
    o%m = 1
    s = ' 2 3 1 7 8 9'
    read(s, '(6i2)') o%m(1:2), k, a(o%m(1):o%m(2)), a(o%m(2)+k)
    if (any(a /= [0, 7, 8, 9, 0, 0])) error stop 20
    ! No item locates another one
    a = 0
    n = 2
    read(s, '(6i2)') k, a(1:n), a(n+1:2*n)
    if (any(a /= [3, 1, 7, 8, 0, 0])) error stop 21

    ! A bound that is the variable of an earlier loop
    a = 0
    n = 2
    k = 1
    s = ' 1 2 3 4 5 6'
    read(s, '(6i2)') (l(k), k=1,n), a(1:k)
    if (any(l /= [1, 2]) .or. any(a /= [3, 4, 5, 0, 0, 0])) error stop 22

    ! A large section with constant bounds, which stays one loop
    big = 0
    write(text, '(i2,20000i1)') 2, (mod(k, 10), k=1,20000)
    read(text, '(i2,20000i1)') n, big(:,n)
    if (n /= 2 .or. any(big(:,1) /= 0)) error stop 23
    do k = 1, 20000
        if (big(k,2) /= mod(k, 10)) error stop 24
    end do

    ! The variable of a loop with constant bounds
    a = 0
    k = 1
    s = ' 1 2 3 4 5 6'
    read(s, '(6i2)') (l(k), k=1,2), a(1:k)
    if (any(a /= [3, 4, 5, 0, 0, 0]) .or. k /= 3) error stop 25
    a = 0
    k = 1
    read(s, '(6i2)') (l(k), k=1,2), a(k)
    if (any(a /= [0, 0, 3, 0, 0, 0])) error stop 26

    ! Strides that are not positive constants
    a = 0
    n = 1
    m = 1
    s = ' 5 2 7 8 9'
    read(s, '(6i2)') n, m, a(1:n:m)
    if (any(a /= [7, 0, 8, 0, 9, 0])) error stop 27
    a = 0
    n = 1
    s = ' 3 7 8 9'
    read(s, '(6i2)') n, a(n:1:-1)
    if (any(a /= [9, 8, 7, 0, 0, 0])) error stop 28

    ! Subscripts that use the elements that are read are evaluated once
    b = 0
    b(1,1) = 2
    read(s, '(6i2)') n, b(b(1,1),1:n)
    if (any(b(2,:) /= [7, 8, 9]) .or. b(1,1) /= 2) error stop 29
    b = 0
    b(1,1) = 1
    read(s, '(6i2)') n, b(b(1,1),1:n)
    if (any(b(1,:) /= [7, 8, 9])) error stop 30

    ! A function that is not pure is called once
    b = 0
    calls = 0
    s = ' 2 6 7 8 9'
    read(s, '(6i2)') n, b(counted(1):n,counted(2):3)
    if (any(b /= reshape([0, 0, 0, 6, 7, 0, 8, 9, 0], [3, 3]))) error stop 31
    if (calls /= 2) error stop 32

    ! The imaginary parts of a section
    z = (0, 0)
    s = ' 2 7 8'
    read(s, '(i2,2f2.0)') n, z(1:n)%im
    if (any(z /= [(0, 7), (0, 8), (0, 0)])) error stop 33

    ! A loop whose bounds use the variable of an earlier loop, also in an array
    a = 0
    n = 2
    k = 1
    s = ' 1 2 3 4 5 6'
    read(s, '(6i2)') (l(k), k=1,n), (a(m), m=k,sum(l(1:k-1))+1)
    if (any(a /= [0, 0, 3, 4, 0, 0])) error stop 34

    ! A later item redefines the bound of a loop whose variable is used in an
    ! array operand
    a = 0
    n = 2
    k = 1
    read(s, '(6i2)') (l(k), k=1,n), n, a(count([1, 2, 3, 4] <= k))
    if (n /= 3 .or. any(a /= [0, 0, 4, 0, 0, 0])) error stop 35

    print *, "ok"
end program
