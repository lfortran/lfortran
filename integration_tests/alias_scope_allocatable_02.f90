! Under --fast the elements of distinct allocatable arrays of a procedure
! are assumed not to overlap. MOVE_ALLOC gives the data of one allocatable
! to another one, so the same elements are reached through both names.
program alias_scope_allocatable_02
implicit none
integer :: n

n = 64 + command_argument_count()
call moved_allocation(n)
print *, "ok"

contains

    subroutine moved_allocation(n)
        integer, intent(in) :: n
        real(8), allocatable :: a(:), b(:), c(:)
        integer :: i, k
        allocate(a(n), b(n))
        do i = 1, n
            a(i) = i
            b(i) = 0
        end do
        do k = 1, 2
            ! c takes the data of a, and a is allocated again.
            call move_alloc(a, c)
            allocate(a(n))
            do i = 1, n
                a(i) = c(i) + b(i)
            end do
            do i = 1, n - 1
                b(i) = c(i+1)
                c(i) = a(i) * 2
            end do
            deallocate(c)
        end do
        if (abs(a(1) - 3) > 1d-12) error stop 1
        if (abs(a(n-1) - (2*n - 1)) > 1d-12) error stop 2
        if (abs(b(n-1) - n) > 1d-12) error stop 3
    end subroutine

end program
