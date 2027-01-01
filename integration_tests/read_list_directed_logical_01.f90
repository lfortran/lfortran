! A logical value of a list-directed READ from an internal file is an optional
! period, then T or F, then any characters up to a separator.
program read_list_directed_logical_01
    implicit none
    character(8) :: s(8) = [character(8) :: 'Tabc', 'fabc', '.tx', &
        '.falsey', 't.f', 'F.t.', 'truefals', '.F']
    character(8) :: bad(4) = [character(8) :: 'xT', '.', '..T', '.xT']
    character(60) :: rec
    logical :: l, a(4)
    integer :: i, ios

    do i = 1, size(s)
        l = mod(i, 2) == 0
        read(s(i), *) l
        if (l .neqv. mod(i, 2) == 1) error stop 1
        a(1) = mod(i, 2) == 0
        read(s(i), *) a(1:1)
        if (a(1) .neqv. mod(i, 2) == 1) error stop 2
    end do
    do i = 1, size(bad)
        l = .true.
        read(bad(i), *, iostat=ios) l
        if (ios <= 0 .or. .not. l) error stop 3
        read(bad(i), *, iostat=ios) a
        if (ios <= 0) error stop 4
    end do

    rec = 'Tabc,.falsey 2*Tx'
    a = [.false., .true., .false., .false.]
    read(rec, *) a
    if (any(a .neqv. [.true., .false., .true., .true.])) error stop 5
    rec = 'Tabc /Tx'
    a = .false.
    read(rec, *) a
    if (any(a .neqv. [.true., .false., .false., .false.])) error stop 6
    rec = 't' // repeat('a', 30) // ' .f' // repeat('b', 20)
    a = [.false., .true., .true., .true.]
    read(rec, *) a(1), a(2)
    if (any(a .neqv. [.true., .false., .true., .true.])) error stop 7

    print *, "ok"
end program
