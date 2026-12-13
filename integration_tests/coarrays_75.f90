! Deallocating an unallocated allocatable coarray is an error condition
! (F2023 9.7.3.2), reported through STAT= and ERRMSG=.
program coarrays_75
    implicit none
    integer, allocatable :: a[:]
    integer :: s
    character(len=100) :: msg

    s = 0
    msg = ""
    deallocate(a, stat=s, errmsg=msg)
    if (s == 0) error stop 1
    if (len_trim(msg) == 0) error stop 2

    allocate(a[*])
    deallocate(a, stat=s)
    if (s /= 0) error stop 3
    if (allocated(a)) error stop 8

    ! the coarray is unallocated again
    deallocate(a, stat=s)
    if (s == 0) error stop 4

    call local_case()
    print *, "ok"

contains

    subroutine local_case()
        integer, allocatable :: b(:)[:]
        integer :: st
        st = 0
        deallocate(b, stat=st)
        if (st == 0) error stop 5
        allocate(b(3)[*])
        deallocate(b, stat=st)
        if (st /= 0) error stop 6
        deallocate(b, stat=st)
        if (st == 0) error stop 7
    end subroutine

end program
