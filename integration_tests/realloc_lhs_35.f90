! An allocation in one select type branch and an implied reallocation in a
! sibling branch: the promotion of the allocatable to a fixed-size array must
! see the sibling branch's ReAlloc (issue #19958).
program realloc_lhs_35
    implicit none
    class(*), allocatable :: g
    integer, allocatable :: joins(:)
    integer :: i, n
    n = 3
    allocate(g, source=1)
    select type (g)
    type is (real)
        allocate(joins(0))
    type is (integer)
        joins = [(i, i = 1, n)]
    end select
    if (size(joins) /= 3) error stop 1
    do i = 1, n
        if (joins(i) /= i) error stop 2
    end do
end program
