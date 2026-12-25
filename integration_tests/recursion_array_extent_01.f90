! The extents of a local array belong to one call of a recursive procedure:
! after a recursive call returns, they are what they were before it.
module recursion_array_extent_01_m
    implicit none
    integer :: wrong = 0
    integer :: total = 0
contains
    recursive subroutine automatic(n)
        integer, intent(in) :: n
        integer :: a(n)
        a = n
        if (n > 1) call automatic(n - 1)
        if (size(a) /= n) wrong = wrong + 1
        if (sum(a) /= n*n) wrong = wrong + 1
    end subroutine

    recursive subroutine two_dimensions(m, n)
        integer, intent(in) :: m, n
        integer :: a(m, n)
        a = 1
        if (n > 1) call two_dimensions(m + 1, n - 1)
        if (size(a, 1) /= m) wrong = wrong + 1
        if (size(a, 2) /= n) wrong = wrong + 1
        if (sum(a) /= m*n) wrong = wrong + 1
    end subroutine

    recursive subroutine allocated_once(n)
        integer, intent(in) :: n
        integer, allocatable :: a(:)
        allocate(a(n))
        a(:) = n
        if (n > 1) call allocated_once(n - 1)
        if (size(a) /= n) wrong = wrong + 1
        if (sum(a) /= n*n) wrong = wrong + 1
    end subroutine

    ! Two procedures that call each other. The array has the size of an
    ! assumed-shape argument and is passed on after the recursive call.
    recursive subroutine split(depth)
        integer, intent(in) :: depth
        integer, allocatable :: list(:)
        if (depth > 3) return
        allocate(list(depth + 1))
        list(:) = depth
        call insert(list, depth)
    end subroutine

    recursive subroutine insert(list, depth)
        integer, intent(in) :: list(:)
        integer, intent(in) :: depth
        integer, allocatable :: work(:)
        integer :: i
        allocate(work(size(list)))
        do i = 1, size(list)
            work(:) = list
            call record(work, depth)
            call split(depth + 1)
        end do
    end subroutine

    subroutine record(list, depth)
        integer, intent(in) :: list(:)
        integer, intent(in) :: depth
        if (size(list) /= depth + 1) wrong = wrong + 1
        total = total + sum(list)
    end subroutine
end module

program recursion_array_extent_01
    use recursion_array_extent_01_m
    implicit none

    call automatic(4)
    if (wrong /= 0) error stop
    call two_dimensions(2, 3)
    if (wrong /= 0) error stop
    call allocated_once(4)
    if (wrong /= 0) error stop
    call split(1)
    if (wrong /= 0) error stop
    ! Calls of record times the sum of its list, at the depths 1, 2 and 3
    if (total /= 2*2 + 6*6 + 24*12) error stop
    print *, "ok"
end program
