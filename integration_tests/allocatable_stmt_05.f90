program allocatable_stmt_05
    implicit none
    real :: c
    allocatable :: c(:)
    allocatable :: d(:,:)
    integer :: d

    allocate(c(3))
    c = [1.0, 2.0, 3.0]
    if (size(c) /= 3) error stop
    if (abs(sum(c) - 6.0) > 1.0e-6) error stop

    allocate(d(2, 3))
    d = 7
    if (size(d, 1) /= 2 .or. size(d, 2) /= 3) error stop
    if (sum(d) /= 42) error stop

    deallocate(c, d)
    print *, "ok"
end program allocatable_stmt_05
