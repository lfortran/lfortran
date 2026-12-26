program arena_associate_01
    ! A local allocatable array that is reallocated by a procedure called in
    ! an ASSOCIATE construct
    implicit none
    integer :: i
    do i = 1, 3
        call check(5)
    end do
    print *, "ok"
contains
    subroutine check(n)
        integer, intent(in) :: n
        integer, allocatable :: a(:)
        allocate(a(n))
        a = 3
        associate (m => n)
            call grow(a, 3000*m)
        end associate
        if (size(a) /= 3000*n) error stop 1
        if (any(a /= 4)) error stop 2
    end subroutine
    subroutine grow(a, n)
        integer, allocatable, intent(inout) :: a(:)
        integer, intent(in) :: n
        if (any(a /= 3)) error stop 3
        deallocate(a)
        allocate(a(n))
        a = 4
    end subroutine
end program
