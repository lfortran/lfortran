program read_implied_do_2
    ! READ implied-do lists with an array section: constant outer bounds
    ! (#15529), section bounds that are pointers, allocatables or depend on
    ! the loop variable (#18938)
    implicit none
    integer :: b(2,3), j, n, u
    integer, target :: w(4,3), lo
    integer, pointer :: p(:,:), lp
    integer, allocatable :: la
    real :: c(3,2)
    character(len=12) :: s = '1 2 3 4 5 6'
    character(len=12) :: sf = ' 1 2 3 4 5 6'

    ! constant outer bound, list-directed, internal unit
    b = 0
    read(s, *) (b(:,j), j=1,3)
    if (any(b /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop

    ! constant outer bound, formatted, internal unit
    b = 0
    read(sf, '(6i2)') (b(:,j), j=1,3)
    if (any(b /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop

    ! constant outer bound, formatted, external unit
    open(newunit=u, status='scratch', form='formatted')
    write(u, '(6i2)') 1, 2, 3, 4, 5, 6
    rewind(u)
    b = 0
    read(u, '(6i2)') (b(:,j), j=1,3)
    close(u)
    if (any(b /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop

    ! constant outer bound, list-directed, external unit
    open(newunit=u, status='scratch', form='formatted')
    write(u, *) 1, 2, 3, 4, 5, 6
    rewind(u)
    b = 0
    read(u, *) (b(:,j), j=1,3)
    close(u)
    if (any(b /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop

    ! constant outer bound, unformatted
    open(newunit=u, status='scratch', form='unformatted')
    write(u) 1, 2, 3, 4, 5, 6
    rewind(u)
    b = 0
    read(u) (b(:,j), j=1,3)
    close(u)
    if (any(b /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop

    ! a pointer to a strided section, constant and run-time outer bounds
    n = 3
    w = 0
    p => w(1:4:2, :)
    read(s, *) (p(:,j), j=1,3)
    if (any(w(1:4:2,:) /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop
    if (any(w(2:4:2,:) /= 0)) error stop
    w = 0
    read(s, *) (p(:,j), j=1,n)
    if (any(w(1:4:2,:) /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop
    if (any(w(2:4:2,:) /= 0)) error stop

    ! a section bound that depends on the loop variable
    n = 2
    c = 0
    read(s, *) (c(j:, j), j=1,n)
    if (any(c /= reshape([1., 2., 3., 0., 4., 5.], [3, 2]))) error stop

    ! a pointer and an allocatable section bound
    lo = 2
    lp => lo
    c = 0
    read(s, *) (c(lp:, j), j=1,n)
    if (any(c /= reshape([0., 1., 2., 0., 3., 4.], [3, 2]))) error stop
    allocate(la)
    la = 2
    c = 0
    read(s, *) (c(la:, j), j=1,n)
    if (any(c /= reshape([0., 1., 2., 0., 3., 4.], [3, 2]))) error stop

    print *, b
    print *, w
    print *, c
end program
