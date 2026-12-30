program coarrays_165
    ! move_alloc of allocatable coarrays with STAT= and ERRMSG=: the moved
    ! coarray can still be read from the other images.
    implicit none
    integer, allocatable :: a(:)[:], b(:)[:]
    integer :: st, i
    character(len=100) :: msg
    allocate(a(3)[*])
    allocate(b(2)[*])
    a = this_image() * [1, 2, 3]
    b = -1
    sync all
    st = 99
    msg = ""
    call move_alloc(a, b, stat=st, errmsg=msg)
    if (st /= 0) error stop "stat"
    if (allocated(a)) error stop "a is allocated"
    if (.not. allocated(b)) error stop "b is not allocated"
    if (size(b) /= 3) error stop "size"
    if (any(b /= this_image() * [1, 2, 3])) error stop "local data"
    do i = 1, num_images()
        if (any(b(:)[i] /= i * [1, 2, 3])) error stop "remote data"
    end do
    sync all
    deallocate(b)
    if (this_image() == 1) print *, "ok"
end program coarrays_165
