program read_implied_do_3
    ! READ implied-do lists with a whole-array item (#20214)
    implicit none
    type :: box_t
        integer :: v(2)
    end type
    type :: pt_t
        integer :: x
        real(8) :: y
    end type

    integer :: u, step, ios, i, j, n, m
    integer :: mat(0:1, 2:3)
    real(8) :: time, Jvec(3), Jdummy(3)
    real(8), allocatable :: dyn(:)
    type(box_t) :: boxes(2)
    type(pt_t) :: pts(2)
    character(len=48) :: s

    n = 2
    m = 2

    ! list-directed, external unit, runtime bound (QE all_currents pattern)
    open(newunit=u, status='scratch')
    write(u, *) 1, 0.5d0, 1.0d0, 2.0d0, 3.0d0, &
                10.0d0, 20.0d0, 30.0d0, 40.0d0, 50.0d0, 60.0d0
    rewind(u)
    Jvec = 0.0d0
    Jdummy = 0.0d0
    read(u, *, iostat=ios) step, time, Jvec, (Jdummy, i=1, n)
    close(u)
    if (ios /= 0) error stop 1
    if (step /= 1) error stop 2
    if (abs(time - 0.5d0) > 1.0d-12) error stop 3
    if (any(abs(Jvec - [1.0d0, 2.0d0, 3.0d0]) > 1.0d-12)) error stop 4
    if (any(abs(Jdummy - [40.0d0, 50.0d0, 60.0d0]) > 1.0d-12)) error stop 5

    ! list-directed, internal unit, runtime and constant bounds
    s = '1 2 3 4 5 6'
    Jdummy = 0.0d0
    read(s, *) (Jdummy, i=1, n)
    if (any(abs(Jdummy - [4.0d0, 5.0d0, 6.0d0]) > 1.0d-12)) error stop 6
    Jdummy = 0.0d0
    read(s, *) (Jdummy, i=1, 2)
    if (any(abs(Jdummy - [4.0d0, 5.0d0, 6.0d0]) > 1.0d-12)) error stop 7

    ! 2D array with non-default lower bounds (column-major order)
    s = '1 2 3 4 5 6 7 8'
    mat = 0
    read(s, *) (mat, i=1, n)
    if (any(reshape(mat, [4]) /= [5, 6, 7, 8])) error stop 8

    ! formatted, external and internal units, runtime bound
    open(newunit=u, status='scratch', form='formatted')
    write(u, '(6f4.1)') 1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0
    rewind(u)
    Jdummy = 0.0d0
    read(u, '(6f4.1)') (Jdummy, i=1, n)
    close(u)
    if (any(abs(Jdummy - [4.0d0, 5.0d0, 6.0d0]) > 1.0d-12)) error stop 9

    s = ' 1.0 2.0 3.0 4.0 5.0 6.0'
    Jdummy = 0.0d0
    read(s, '(6f4.1)') (Jdummy, i=1, n)
    if (any(abs(Jdummy - [4.0d0, 5.0d0, 6.0d0]) > 1.0d-12)) error stop 10

    ! unformatted, external unit, runtime bound
    open(newunit=u, status='scratch', form='unformatted')
    write(u) 10.0d0, 20.0d0, 30.0d0, 40.0d0, 50.0d0, 60.0d0
    rewind(u)
    Jdummy = 0.0d0
    read(u) (Jdummy, i=1, n)
    close(u)
    if (any(abs(Jdummy - [40.0d0, 50.0d0, 60.0d0]) > 1.0d-12)) error stop 11

    ! allocatable array in implied-do loop
    allocate(dyn(3))
    dyn = 0.0d0
    s = '7 8 9 10 11 12'
    read(s, *) (dyn, i=1, n)
    if (any(abs(dyn - [10.0d0, 11.0d0, 12.0d0]) > 1.0d-12)) error stop 12

    ! derived-type array component in implied-do loop
    s = '11 12 21 22'
    boxes(1)%v = 0
    boxes(2)%v = 0
    read(s, *) (boxes(i)%v, i=1, n)
    if (any(boxes(1)%v /= [11, 12])) error stop 13
    if (any(boxes(2)%v /= [21, 22])) error stop 14

    ! nested implied-do loop with whole-array item
    s = '1 2 3 4 5 6 7 8 9 10 11 12'
    Jdummy = 0.0d0
    read(s, *) ((Jdummy, j=1, m), i=1, n)
    if (any(abs(Jdummy - [10.0d0, 11.0d0, 12.0d0]) > 1.0d-12)) error stop 15

    ! derived-type whole array with mixed scalar members in runtime-bound implied-do
    s = '1 1.5 2 2.5 3 3.5 4 4.5'
    pts(1)%x = 0; pts(1)%y = 0.0d0
    pts(2)%x = 0; pts(2)%y = 0.0d0
    read(s, *) (pts, i=1, n)
    if (pts(1)%x /= 3 .or. abs(pts(1)%y - 3.5d0) > 1.0d-12) error stop 16
    if (pts(2)%x /= 4 .or. abs(pts(2)%y - 4.5d0) > 1.0d-12) error stop 17

    ! derived-type whole array whose member is itself an array
    s = '1 2 3 4 5 6 7 8'
    boxes(1)%v = 0
    boxes(2)%v = 0
    read(s, *) (boxes, i=1, n)
    if (any(boxes(1)%v /= [5, 6])) error stop 18
    if (any(boxes(2)%v /= [7, 8])) error stop 19

    print *, "ok"
end program
