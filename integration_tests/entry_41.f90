! INTENT(OUT) dummy arguments of a procedure that is called through an entry
! point: default initialization, and deallocation of allocatable variables and
! components.
module entry_41_mod
    implicit none
    type :: t
        integer :: i = 5
        integer, allocatable :: a(:)
    end type
contains
    subroutine s(x, v, n, keep)
        type(t), intent(out) :: x
        integer, allocatable, intent(out) :: v(:), n
        type(t), intent(inout) :: keep
        if (x%i /= 5 .or. allocated(x%a)) error stop
        if (allocated(v) .or. allocated(n)) error stop
        if (keep%i /= 4 .or. .not. allocated(keep%a)) error stop
        x%i = 1
        return

        entry e(v, x, n, keep)
        if (x%i /= 5 .or. allocated(x%a)) error stop
        if (allocated(v) .or. allocated(n)) error stop
        if (keep%i /= 4 .or. .not. allocated(keep%a)) error stop
        x%i = 2
    end subroutine

    integer function f(x)
        type(t), intent(out) :: x
        integer :: g
        f = x%i + 1
        return

        entry g(x)
        g = x%i + 2
        if (allocated(x%a)) error stop
    end function
end module

program entry_41
    use entry_41_mod
    implicit none
    type(t) :: x, keep
    integer, allocatable :: v(:), n
    integer :: k
    keep%i = 4
    allocate(keep%a(3))
    do k = 1, 2
        call set()
        call s(x, v, n, keep)
        if (x%i /= 1 .or. allocated(x%a) .or. allocated(v) .or. allocated(n)) error stop
        call set()
        call e(v, x, n, keep)
        if (x%i /= 2 .or. allocated(x%a) .or. allocated(v) .or. allocated(n)) error stop
        call set()
        if (f(x) /= 6) error stop
        call set()
        if (g(x) /= 7) error stop
        if (allocated(x%a)) error stop
    end do
contains
    subroutine set()
        x%i = 4
        if (.not. allocated(x%a)) allocate(x%a(2))
        if (.not. allocated(v)) allocate(v(2))
        if (.not. allocated(n)) allocate(n)
    end subroutine
end program
