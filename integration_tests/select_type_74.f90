program select_type_74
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
    if (.not. allocated(joins)) error stop 1
    if (size(joins) /= 3) error stop 2
    if (any(joins /= [1, 2, 3])) error stop 3
    print *, "ok"
end program
