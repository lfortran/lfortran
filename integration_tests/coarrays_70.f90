program coarrays_70
    ! A local allocatable coarray is deallocated when its procedure exits,
    ! so allocating a large one in a loop does not run out of memory.
    implicit none
    integer :: i
    do i = 1, 2000
        call work(mod(i, 2) == 0)
        call maybe_allocate(mod(i, 3) == 0)
    end do
    if (this_image() == 1) print *, "ok"
contains
    subroutine work(early)
        logical, intent(in) :: early
        integer, allocatable :: a(:)[:]
        integer :: tmp
        allocate(a(262144)[*])
        tmp = this_image() ! workaround #20960
        a = tmp
        if (a(1) /= this_image()) error stop 1
        if (early) return
        a = 0
    end subroutine
    subroutine maybe_allocate(flag)
        logical, intent(in) :: flag
        integer, allocatable :: b(:)[:]
        if (flag) allocate(b(262144)[*])
    end subroutine
end program
