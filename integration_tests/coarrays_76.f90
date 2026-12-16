! Allocating an already allocated allocatable coarray is an error condition
! (F2023 9.7.1.3), reported through STAT= and ERRMSG=.
program coarrays_76
    implicit none
    integer, allocatable :: a[:]
    integer :: s
    character(len=100) :: msg

    allocate(a[*], stat=s)
    if (s /= 0) error stop 1

    s = 0
    msg = ""
    allocate(a[*], stat=s, errmsg=msg)
    if (s == 0) error stop 2
    if (len_trim(msg) == 0) error stop 3
    if (.not. allocated(a)) error stop 10

    ! the failed ALLOCATE left the coarray allocated
    deallocate(a, stat=s)
    if (s /= 0) error stop 4

    allocate(a[*], stat=s)
    if (s /= 0) error stop 5

    call local_case()
    call local_case()
    print *, "ok"

contains

    subroutine local_case()
        integer, allocatable :: b(:)[:]
        integer, allocatable, save :: c[:]
        integer, save :: calls = 0
        integer :: st
        calls = calls + 1

        allocate(b(3)[*], stat=st)
        if (st /= 0) error stop 6
        allocate(b(3)[*], stat=st)
        if (st == 0) error stop 7
        if (.not. allocated(b)) error stop 11

        ! c is saved: it is allocated from the second call on
        if (allocated(c) .neqv. (calls > 1)) error stop 12
        allocate(c[*], stat=st)
        if (calls == 1 .and. st /= 0) error stop 8
        if (calls > 1 .and. st == 0) error stop 9
    end subroutine

end program
