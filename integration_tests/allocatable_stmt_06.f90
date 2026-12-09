program allocatable_stmt_06
    implicit real*8 (a-h,o-z)
    allocatable rr(:), pot_dij(:,:)
    allocatable :: d(:,:)
    integer :: d

    mesh = 5
    nkbeta = 3
    allocate(rr(mesh), pot_dij(nkbeta, nkbeta), d(2, 3))
    rr = 2.0d0
    pot_dij = 3.0d0
    d = 7

    if (size(rr) /= 5) error stop
    if (abs(sum(rr) - 10.0d0) > 1.0d-12) error stop
    if (size(pot_dij, 1) /= 3 .or. size(pot_dij, 2) /= 3) error stop
    if (abs(sum(pot_dij) - 27.0d0) > 1.0d-12) error stop
    if (size(d, 1) /= 2 .or. size(d, 2) /= 3) error stop
    if (sum(d) /= 42) error stop

    call sub_alloc(4, res)
    if (abs(res - 10.0d0) > 1.0d-12) error stop

    deallocate(rr, pot_dij, d)
    print *, "ok"
end program allocatable_stmt_06

subroutine sub_alloc(n, total)
    implicit real*8 (a-h,o-z)
    allocatable work(:)
    allocate(work(n))
    do i = 1, n
        work(i) = dble(i)
    end do
    total = sum(work)
    deallocate(work)
end subroutine sub_alloc
