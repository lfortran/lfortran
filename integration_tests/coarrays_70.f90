program coarrays_70
    ! A local allocatable coarray is deallocated when its procedure exits,
    ! so allocating a large one in a loop does not run out of memory.
    implicit none
    integer :: i
    do i = 1, 250
        call work(mod(i, 2) == 0, i == 1)
        call maybe_allocate(mod(i, 3) == 0)
    end do
    if (this_image() == 1) print *, "ok"
contains
    subroutine work(early, fill_all)
        logical, intent(in) :: early, fill_all
        integer, allocatable :: a(:)[:]
        allocate(a(1048576)[*])
        if (fill_all) then
            a = this_image()
        else
            a(1:10) = this_image()
        end if
        if (a(1) /= this_image()) error stop 1
        if (early) return
        a(1:10) = 0
    end subroutine
    subroutine maybe_allocate(flag)
        logical, intent(in) :: flag
        integer, allocatable :: b(:)[:]
        if (flag) allocate(b(1048576)[*])
    end subroutine
end program
