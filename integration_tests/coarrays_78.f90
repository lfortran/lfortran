program coarrays_78
    ! With STAT=, the error of an earlier object in an ALLOCATE or DEALLOCATE
    ! must not be overwritten by the success of a later one.
    implicit none
    integer, allocatable :: a[:], b[:], c[:], x[:]
    integer, allocatable :: p(:)
    integer :: s

    ! DEALLOCATE: a and b are unallocated (errors), x is fine
    allocate(x[*])
    s = 0
    deallocate(a, b, x, stat=s)
    if (s == 0) error stop 1
    if (allocated(x)) deallocate(x)

    ! DEALLOCATE: success first, then an error
    allocate(a[*])
    s = 0
    deallocate(a, b, stat=s)
    if (s == 0) error stop 2
    if (allocated(a)) deallocate(a)

    ! ALLOCATE: c is already allocated (error), x is fine
    allocate(c[*])
    s = 0
    allocate(c[*], x[*], stat=s)
    if (s == 0) error stop 3
    if (allocated(x)) deallocate(x)

    ! ALLOCATE: success first, then an error
    s = 0
    allocate(a[*], c[*], stat=s)
    if (s == 0) error stop 4
    if (allocated(a)) deallocate(a)

    ! coarray and non-coarray objects in the same statement
    allocate(p(5))
    s = 0
    deallocate(b, p, stat=s)
    if (s == 0) error stop 5
    if (allocated(p)) deallocate(p)

    s = 0
    allocate(c[*], p(10), stat=s)
    if (s == 0) error stop 6
    if (allocated(p)) deallocate(p)

    ! no error: everything is allocated and deallocated
    s = 0
    allocate(a[*], p(10), stat=s)
    if (s /= 0) error stop 7
    if (.not. allocated(a)) error stop 8
    if (.not. allocated(p)) error stop 9
    deallocate(a, p, stat=s)
    if (s /= 0) error stop 10
    if (allocated(a)) error stop 11
    if (allocated(p)) error stop 12

    deallocate(c)
    print *, "ok"
end program
