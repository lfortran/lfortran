program read_implied_do_1
    ! READ implied-do lists with a scalar element and an array section and
    ! a run-time bound (#18938)
    implicit none
    integer :: u, i, n, m(3), k(3,2), id(2)
    character :: ct(2)
    character(len=4), allocatable :: names(:)
    real :: c(2,2), f(2,2)
    real, allocatable :: d(:,:)
    character(len=11) :: s = 'H 1 2 O 3 4'
    character(len=14) :: sf = 'H1.02.0O3.04.0'

    n = 2

    ! list-directed, internal unit
    read(s, *) (ct(i), c(:,i), i=1,n)
    if (any(ct /= ['H', 'O'])) error stop
    if (any(c /= reshape([1., 2., 3., 4.], [2, 2]))) error stop

    ! formatted, internal unit
    c = 0
    ct = ' '
    read(sf, '(2(a1,2f3.1))') (ct(i), c(:,i), i=1,n)
    if (any(ct /= ['H', 'O'])) error stop
    if (any(c /= reshape([1., 2., 3., 4.], [2, 2]))) error stop

    ! list-directed, external unit, allocatable arrays
    allocate(names(n), d(3,n))
    open(newunit=u, status='scratch')
    write(u, *) 'ab', 1.0, 2.0, 3.0, 'cd', 4.0, 5.0, 6.0
    write(u, *) 1, 10, 11, 2, 20, 21, 3, 30, 31
    rewind(u)
    read(u, *) (names(i), d(:,i), i=1,n)
    ! a section that is not contiguous
    read(u, *) (m(i), k(i,:), i=1,n+1)
    close(u)
    if (names(1) /= 'ab' .or. names(2) /= 'cd') error stop
    if (any(d /= reshape([1., 2., 3., 4., 5., 6.], [3, 2]))) error stop
    if (any(m /= [1, 2, 3])) error stop
    if (any(k /= reshape([10, 20, 30, 11, 21, 31], [3, 2]))) error stop

    ! unformatted, external unit
    open(newunit=u, status='scratch', form='unformatted')
    write(u) 7, 1.0, 2.0, 8, 3.0, 4.0
    rewind(u)
    read(u) (id(i), f(:,i), i=1,n)
    close(u)
    if (any(id /= [7, 8])) error stop
    if (any(f /= reshape([1., 2., 3., 4.], [2, 2]))) error stop

    print *, ct, c
    print *, names, d
    print *, m, k
    print *, id, f
end program
