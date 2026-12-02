! Under --fast the elements of distinct allocatable arrays of a procedure
! are assumed not to overlap. Each loop below reaches the same elements
! through two names: an associate name for a section of an allocatable,
! a pointer to a section of a TARGET allocatable, overlapping sections of
! one allocatable, and host-associated allocatables. In the first loops the element read through the second name is
! the one stored by the next iteration, so the loop must not be
! vectorized as if the names did not overlap.
program alias_scope_allocatable_01
implicit none
real(8), allocatable :: ha(:), hb(:)
integer :: n

n = 64 + command_argument_count()
call associate_name(n)
call target_pointer(n)
call array_sections(n)
call host_associated(n)
print *, "ok"

contains

    subroutine associate_name(n)
        integer, intent(in) :: n
        real(8), allocatable :: a(:), b(:)
        integer :: i
        allocate(a(n), b(n))
        do i = 1, n
            a(i) = i
        end do
        associate (x => a(2:n))
            do i = 1, n - 1
                a(i) = a(i) + 1
                b(i) = x(i)
            end do
        end associate
        if (abs(b(1) - 2) > 1d-12) error stop 1
        if (abs(b(n-1) - n) > 1d-12) error stop 2
    end subroutine

    subroutine target_pointer(n)
        integer, intent(in) :: n
        real(8), allocatable, target :: t(:)
        real(8), allocatable :: b(:)
        real(8), pointer :: p(:)
        integer :: i
        allocate(t(n), b(n))
        do i = 1, n
            t(i) = i
        end do
        p => t(2:n)
        do i = 1, n - 1
            t(i) = t(i) + 1
            b(i) = p(i)
        end do
        if (abs(b(1) - 2) > 1d-12) error stop 3
        if (abs(b(n-1) - n) > 1d-12) error stop 4
    end subroutine

    subroutine array_sections(n)
        integer, intent(in) :: n
        real(8), allocatable :: a(:), b(:)
        integer :: i, k
        allocate(a(n), b(n))
        do i = 1, n
            a(i) = i
        end do
        ! Each element is computed from the old value of its predecessor.
        a(2:n) = a(1:n-1) * 2
        if (abs(a(2) - 2) > 1d-12) error stop 5
        if (abs(a(n) - 2*(n - 1)) > 1d-12) error stop 6
        do k = 1, 3
            b(1:n-1) = a(2:n)
            a(1:n-1) = b(1:n-1) + a(1:n-1)
        end do
        if (abs(a(1) - 25) > 1d-12) error stop 7
        a(1:n-1) = a(2:n) + a(1:n-1)
        if (abs(a(1) - 65) > 1d-12) error stop 8
    end subroutine

    subroutine host_associated(n)
        integer, intent(in) :: n
        integer :: j
        allocate(ha(n), hb(n))
        do j = 1, n
            hb(j) = j
        end do
        do j = 1, n / 2
            ha(j) = hb(n + 1 - j)
            hb(n + 1 - j) = ha(j) + hb(j)
        end do
        ha(1:n-1) = hb(2:n)
        if (abs(hb(n) - (n + 1)) > 1d-12) error stop 9
        if (abs(ha(n/2) - (n + 1)) > 1d-12) error stop 10
    end subroutine

end program
