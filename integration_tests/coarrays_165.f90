program coarrays_165
    ! move_alloc of allocatable coarrays: STAT= and ERRMSG=, dummy arguments,
    ! a pointer to an element, the same coarray twice, unallocated arguments.
    ! move_alloc and deallocate synchronize the images.
    implicit none
    call test_basic()
    call test_dummies()
    call test_local_from_intent_out()
    call test_pointer()
    call test_same()
    call test_unallocated()
    if (this_image() == 1) print *, "ok"
contains

    subroutine test_basic()
        integer, allocatable :: a(:)[:], b(:)[:]
        integer :: st, i
        character(len=100) :: msg
        allocate(a(3)[*])
        allocate(b(2)[*])
        a = this_image() * [1, 2, 3]
        b = -1
        st = 99
        msg = ""
        call move_alloc(a, b, stat=st, errmsg=msg)
        if (st /= 0) error stop "basic: stat"
        if (allocated(a)) error stop "basic: a is allocated"
        if (.not. allocated(b)) error stop "basic: b is not allocated"
        if (size(b) /= 3) error stop "basic: size"
        if (any(b /= this_image() * [1, 2, 3])) error stop "basic: local data"
        do i = 1, num_images()
            if (any(b(:)[i] /= i * [1, 2, 3])) error stop "basic: remote data"
        end do
        deallocate(b)
    end subroutine

    ! Both arguments are INTENT(INOUT) dummy arguments.
    subroutine test_dummies()
        integer, allocatable :: a(:)[:], b(:)[:]
        allocate(a(2)[*])
        allocate(b(4)[*])
        a = this_image() + [10, 20]
        b = 0
        call do_move(a, b)
        if (allocated(a)) error stop "dummies: a is allocated"
        if (.not. allocated(b)) error stop "dummies: b is not allocated"
        if (size(b) /= 2) error stop "dummies: size"
        if (any(b /= this_image() + [10, 20])) error stop "dummies: local data"
        if (any(b(:)[1] /= 1 + [10, 20])) error stop "dummies: remote data"
        deallocate(b)
    end subroutine

    subroutine do_move(x, y)
        integer, allocatable, intent(inout) :: x(:)[:], y(:)[:]
        call move_alloc(x, y)
    end subroutine

    ! FROM is a local coarray, TO is an INTENT(OUT) dummy argument.
    subroutine test_local_from_intent_out()
        integer, allocatable :: r(:)[:]
        call make(r)
        if (.not. allocated(r)) error stop "intent(out): not allocated"
        if (any(r /= this_image() * [5, 6, 7])) error stop "intent(out): local data"
        if (any(r(:)[num_images()] /= num_images() * [5, 6, 7])) error stop "intent(out): remote data"
        deallocate(r)
    end subroutine

    subroutine make(out)
        integer, allocatable, intent(out) :: out(:)[:]
        integer, allocatable :: tmp(:)[:]
        allocate(tmp(3)[*])
        tmp = this_image() * [5, 6, 7]
        call move_alloc(tmp, out)
        if (allocated(tmp)) error stop "make: tmp is allocated"
    end subroutine

    ! A pointer to an element of FROM points to the same element of TO.
    subroutine test_pointer()
        integer, allocatable, target :: a(:)[:], b(:)[:]
        integer, pointer :: p
        allocate(a(3)[*])
        a = this_image() * [1, 2, 3]
        p => a(2)
        call move_alloc(a, b)
        if (.not. associated(p, b(2))) error stop "pointer: not associated"
        if (p /= this_image() * 2) error stop "pointer: value"
        deallocate(b)
    end subroutine

    ! The same coarray as FROM and TO: it is deallocated.
    subroutine test_same()
        integer, allocatable :: a(:)[:]
        allocate(a(2)[*])
        a = 1
        call move_alloc(a, a)
        if (allocated(a)) error stop "same: a is allocated"
    end subroutine

    ! Both unallocated: only the synchronization and STAT.
    subroutine test_unallocated()
        integer, allocatable :: a(:)[:], b(:)[:]
        integer :: st
        st = 99
        call move_alloc(a, b, stat=st)
        if (st /= 0) error stop "unallocated: stat"
        if (allocated(a) .or. allocated(b)) error stop "unallocated: allocated"
    end subroutine

end program coarrays_165
