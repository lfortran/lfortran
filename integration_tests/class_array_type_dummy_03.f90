! The copy that a call makes of an array argument is not finalized: neither
! the temporary nor the actual after copy-out (issue #17237)
module class_array_type_dummy_03_m
    implicit none
    integer :: nfin = 0, nfin_rank1 = 0
    type :: point
        integer :: tag
        integer, allocatable :: hist(:)
    contains
        final :: fin
    end type
    type, extends(point) :: point3
        integer :: z
    end type
    type :: item
        integer :: tag
    contains
        final :: fin_rank1
    end type
contains
    impure elemental subroutine fin(x)
        type(point), intent(inout) :: x
        nfin = nfin + 1
    end subroutine

    subroutine fin_rank1(x)
        type(item), intent(inout) :: x(:)
        nfin_rank1 = nfin_rank1 + 1
    end subroutine

    integer function tag_sum(pts)
        type(point), intent(in) :: pts(:)
        tag_sum = sum(pts%tag)
    end function

    subroutine bump(pts)
        type(point), intent(inout) :: pts(:)
        integer :: i
        integer, allocatable :: h(:)
        do i = 1, size(pts)
            pts(i)%tag = pts(i)%tag + 100
            allocate(h(size(pts(i)%hist) + 1))
            h(1:size(h) - 1) = pts(i)%hist
            h(size(h)) = pts(i)%tag
            call move_alloc(h, pts(i)%hist)
        end do
    end subroutine

    subroutine bump_items(x)
        type(item), contiguous, intent(inout) :: x(:)
        x%tag = x%tag + 100
    end subroutine
end module

program class_array_type_dummy_03
    use class_array_type_dummy_03_m
    implicit none
    class(point), allocatable :: c(:), d(:)
    type(item), allocatable :: t(:)
    integer :: i
    allocate(point3 :: c(3))
    allocate(point :: d(2))
    do i = 1, 3
        c(i)%tag = i
        allocate(c(i)%hist(1))
        c(i)%hist(1) = i
    end do
    do i = 1, 2
        d(i)%tag = i
        allocate(d(i)%hist(0))
    end do
    allocate(t(5))
    t%tag = [1, 2, 3, 4, 5]

    nfin = 0
    nfin_rank1 = 0
    if (tag_sum(c) /= 6) error stop 1
    call bump(c)
    if (any(c%tag /= [101, 102, 103])) error stop 2
    do i = 1, 3
        if (size(c(i)%hist) /= 2) error stop 3
        if (c(i)%hist(2) /= 100 + i) error stop 4
    end do
    if (tag_sum(d) /= 3) error stop 5
    call bump(d)
    if (any(d%tag /= [101, 102])) error stop 6
    call bump_items(t(1:5:2))
    if (any(t%tag /= [101, 2, 103, 4, 105])) error stop 7
    if (nfin /= 0) error stop 8
    if (nfin_rank1 /= 0) error stop 9
    print *, "OK"
end program
