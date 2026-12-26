! The results of a function and of its ENTRY with the same characteristics are
! the same variable.
module entry_result_storage_01_mod
    implicit none
contains
    function running_max(x) result(r1)
        real(8), intent(in) :: x(64)
        real(8) :: r1(64), r2(64)
        integer :: i
        r1(1) = x(1)
        do i = 2, 64
            r1(i) = max(r1(i-1), x(i))
        end do
        return
    entry running_sum(x) result(r2)
        r2(1) = x(1)
        do i = 2, 64
            r2(i) = r1(i-1) + x(i)
        end do
    end function
end module

program entry_result_storage_01
    use entry_result_storage_01_mod
    implicit none
    real(8) :: x(64), r(64)
    integer :: i
    x = [(1d0*i, i = 1, 64)]
    r = running_sum(x)
    if (any(abs(r - [(i*(i + 1)/2d0, i = 1, 64)]) > 1d-12)) error stop 1
    r = running_max(x(64:1:-1))
    if (any(abs(r - 64) > 1d-12)) error stop 2
    print *, "ok"
end program
