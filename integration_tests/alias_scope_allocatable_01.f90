! Under --fast the elements of distinct allocatable arrays of a procedure
! are assumed not to overlap. Each procedure below works on allocatable
! dummy arguments or host-associated allocatables and reaches some of the
! same elements through a second name: an associate name for a section, a
! pointer to a section of a TARGET allocatable, overlapping sections, and
! an allocatable that a function result is moved into. In the first loops
! the element read through the second name is the one stored by the next
! iteration, so the loop must not be vectorized as if the names did not
! overlap.
module alias_scope_allocatable_01_m
implicit none
contains

    subroutine associate_name(a, b, n)
        real(8), allocatable, intent(inout) :: a(:), b(:)
        integer, intent(in) :: n
        integer :: i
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

    subroutine target_pointer(t, b, n)
        real(8), allocatable, target, intent(inout) :: t(:)
        real(8), allocatable, intent(inout) :: b(:)
        integer, intent(in) :: n
        real(8), pointer :: p(:)
        integer :: i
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

    subroutine array_sections(a, b, n)
        real(8), allocatable, intent(inout) :: a(:), b(:)
        integer, intent(in) :: n
        integer :: i, k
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

    ! Whole complex elements are copied through a vector subscript.
    subroutine complex_scatter(z, w, idx, n)
        complex(8), allocatable, intent(inout) :: z(:), w(:)
        integer, allocatable, intent(inout) :: idx(:)
        integer, intent(in) :: n
        integer :: i
        do i = 1, n
            z(i) = cmplx(i, -i, kind=8)
            idx(i) = n + 1 - i
        end do
        do i = 1, n
            w(idx(i)) = z(i)
        end do
        do i = 1, n - 1
            z(i) = w(i) + z(i + 1)
        end do
        if (abs(w(1) - cmplx(n, -n, kind=8)) > 1d-12) error stop 9
        if (abs(z(1) - cmplx(n + 2, -n - 2, kind=8)) > 1d-12) error stop 10
        if (abs(z(n-1) - cmplx(2 + n, -2 - n, kind=8)) > 1d-12) error stop 11
    end subroutine

    function ramp(n) result(r)
        integer, intent(in) :: n
        real(8), allocatable :: r(:)
        integer :: i
        allocate(r(n))
        do i = 1, n
            r(i) = 10 * i
        end do
    end function

    ! The allocation of the function result is moved into c.
    subroutine moved_result(b, c, n)
        real(8), allocatable, intent(inout) :: b(:), c(:)
        integer, intent(in) :: n
        integer :: i
        do i = 1, n
            b(i) = i
        end do
        c = ramp(n)
        do i = 1, n - 1
            c(i) = c(i) + b(i)
            b(i) = c(i + 1)
        end do
        if (abs(c(1) - 11) > 1d-12) error stop 12
        if (abs(b(1) - 20) > 1d-12) error stop 13
        if (abs(b(n-1) - 10*n) > 1d-12) error stop 14
    end subroutine

end module

program alias_scope_allocatable_01
use alias_scope_allocatable_01_m
implicit none
real(8), allocatable :: a(:), b(:), c(:), ha(:), hb(:)
real(8), allocatable, target :: t(:)
complex(8), allocatable :: z(:), w(:)
integer, allocatable :: idx(:)
integer :: n

n = 64 + command_argument_count()
allocate(a(n), b(n), t(n), z(n), w(n), idx(n))
call associate_name(a, b, n)
call target_pointer(t, b, n)
call array_sections(a, b, n)
call complex_scatter(z, w, idx, n)
call moved_result(b, c, n)
call host_associated()
print *, "ok"

contains

    subroutine host_associated()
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
        if (abs(hb(n) - (n + 1)) > 1d-12) error stop 15
        if (abs(ha(n/2) - (n + 1)) > 1d-12) error stop 16
    end subroutine

end program
