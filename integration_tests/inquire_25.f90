program inquire_25
    ! INQUIRE output specifiers with derived-type components and array elements.
    implicit none

    type :: inquire_state
        logical :: exists
        logical :: opened
        logical :: named
        logical :: pending
        integer :: iostat
        integer :: num
        integer :: recl
        integer :: nextrec
        integer(8) :: sz
        integer(8) :: pos
        character(len=64) :: fname
        character(len=16) :: access
        character(len=16) :: form
        character(len=16) :: action
    end type inquire_state

    type :: inquire_ptr_state
        logical, pointer :: p_exists => null()
        logical, allocatable :: a_exists
        integer, allocatable :: a_iostat
        integer, pointer :: p_recl => null()
        integer(8), allocatable :: a_sz
    end type inquire_ptr_state

    type(inquire_state) :: st
    type(inquire_ptr_state) :: pst
    logical :: larr(4)
    logical, target :: lt
    integer :: iarr(3)
    integer, target :: it
    integer :: u, ios, iol_val
    character(len=*), parameter :: missing_file = "inquire_25_nonexistent_xyz.txt"
    character(len=*), parameter :: test_file = "inquire_25_tmp.txt"

    ! 1. Inquire nonexistent file into derived-type components
    st%exists = .true.
    st%opened = .true.
    st%named = .true.
    st%iostat = 99
    st%num = 42
    st%sz = 123
    inquire(file=missing_file, exist=st%exists, opened=st%opened, &
            named=st%named, iostat=st%iostat, number=st%num, size=st%sz)
    if (st%exists) error stop 1
    if (st%opened) error stop 2
    if (st%iostat /= 0) error stop 3
    if (st%num /= -1) error stop 4
    if (st%sz /= -1) error stop 5

    ! 2. Open a file, write data, and inquire by unit and by file
    open(newunit=u, file=test_file, status="replace", action="readwrite", &
         form="formatted", access="sequential", iostat=ios)
    if (ios /= 0) error stop 6
    write(u, '(A)') "hello"
    flush(u)

    st%exists = .false.
    st%opened = .false.
    st%named = .false.
    st%pending = .true.
    st%iostat = 99
    st%num = -1
    st%recl = -1
    st%sz = -1
    st%pos = -1
    st%fname = ""
    st%access = ""
    st%form = ""
    st%action = ""

    inquire(unit=u, exist=st%exists, opened=st%opened, named=st%named, &
            pending=st%pending, iostat=st%iostat, number=st%num, &
            recl=st%recl, size=st%sz, pos=st%pos, &
            name=st%fname, access=st%access, form=st%form, action=st%action)
    if (.not. st%exists) error stop 7
    if (.not. st%opened) error stop 8
    if (.not. st%named) error stop 9
    if (st%pending) error stop 10
    if (st%iostat /= 0) error stop 11
    if (st%num /= u) error stop 12
    if (st%sz < 5) error stop 13
    if (index(st%fname, test_file) == 0) error stop 14
    if (trim(st%access) /= "SEQUENTIAL") error stop 15
    if (trim(st%form) /= "FORMATTED") error stop 16
    if (trim(st%action) /= "READWRITE") error stop 17

    ! 3. Inquire open file by filename into derived-type components
    st%exists = .false.
    st%opened = .false.
    st%num = -1
    st%iostat = 99
    inquire(file=test_file, exist=st%exists, opened=st%opened, &
            number=st%num, iostat=st%iostat)
    if (.not. st%exists) error stop 18
    if (.not. st%opened) error stop 19
    if (st%num /= u) error stop 20
    if (st%iostat /= 0) error stop 21

    ! 4. Inquire into array elements
    larr = .false.
    larr(4) = .true.
    iarr = 99
    inquire(unit=u, exist=larr(1), opened=larr(2), named=larr(3), &
            pending=larr(4), iostat=iarr(1), number=iarr(2), name=st%fname)
    if (.not. larr(1)) error stop 22
    if (.not. larr(2)) error stop 23
    if (.not. larr(3)) error stop 24
    if (larr(4)) error stop 25
    if (iarr(1) /= 0) error stop 26
    if (iarr(2) /= u) error stop 27

    close(u, status="delete", iostat=ios)
    if (ios /= 0) error stop 28

    ! 5. Direct-access file to exercise nextrec= with derived-type component
    open(newunit=u, file=test_file, status="replace", access="direct", &
         form="unformatted", recl=16, iostat=ios)
    if (ios /= 0) error stop 29
    st%nextrec = -1
    st%iostat = 99
    inquire(unit=u, nextrec=st%nextrec, iostat=st%iostat)
    if (st%iostat /= 0) error stop 30
    if (st%nextrec /= 1) error stop 31
    close(u, status="delete", iostat=ios)
    if (ios /= 0) error stop 32

    ! 6. Confirm deleted file no longer exists
    st%exists = .true.
    inquire(file=test_file, exist=st%exists)
    if (st%exists) error stop 33

    ! 7. Inquire into pointer and allocatable derived-type components
    lt = .true.
    it = -1
    pst%p_exists => lt
    pst%p_recl => it
    allocate(pst%a_exists, source=.true.)
    allocate(pst%a_iostat, source=99)
    allocate(pst%a_sz, source=123_8)
    inquire(file=missing_file, exist=pst%p_exists, opened=pst%a_exists, &
            iostat=pst%a_iostat, size=pst%a_sz)
    if (pst%p_exists) error stop 34
    if (pst%a_exists) error stop 35
    if (pst%a_iostat /= 0) error stop 36
    if (pst%a_sz /= -1_8) error stop 37

    ! 8. Inquire iolength into plain, pointer, and allocatable derived-type components
    iol_val = 42
    st%recl = -1
    pst%p_recl = -1
    pst%a_iostat = -1
    inquire(iolength=st%recl) iol_val
    inquire(iolength=pst%p_recl) iol_val
    inquire(iolength=pst%a_iostat) iol_val
    if (st%recl <= 0) error stop 38
    if (pst%p_recl /= st%recl) error stop 39
    if (pst%a_iostat /= st%recl) error stop 40

    deallocate(pst%a_exists, pst%a_iostat, pst%a_sz)

    print *, "ok"
end program inquire_25
