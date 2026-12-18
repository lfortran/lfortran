subroutine sum_iloc(nloc, iloc, nmo, res)
    implicit none
    integer nloc, iloc(nmo), nmo, res
    integer i
    res = 0
    do i = 1, nloc
        res = res + iloc(i)
    end do
end subroutine

program arrays_forward_dim_same_line_01
    implicit none
    integer :: a(4), res
    a = [2, 4, 6, 8]
    call sum_iloc(3, a, 4, res)
    if (res /= 12) error stop 1
    print *, "ok"
end program
