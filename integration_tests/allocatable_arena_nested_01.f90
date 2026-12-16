module allocatable_arena_nested_01_mod
    implicit none
contains
    subroutine compute(n, x, out_sum)
        integer, intent(in) :: n
        real(8), intent(in) :: x(n)
        real(8), intent(out) :: out_sum
        real(8), allocatable :: tmp1(:), tmp2(:)
        integer :: i, mloc(1)

        allocate(tmp1(n), tmp2(n))
        do i = 1, n
            tmp1(i) = x(i) * 2.0d0
            tmp2(i) = x(i) + 1.0d0
        end do
        ! MAXLOC lowers to a nested Function_t; tmp1/tmp2 are unrelated to it
        ! and remain eligible for arena stack promotion.
        mloc = maxloc(x)
        block
            integer :: k
            k = mloc(1)
            out_sum = tmp1(k)
        end block
        do i = 1, n
            out_sum = out_sum + tmp2(i)
        end do
        deallocate(tmp1, tmp2)
    end subroutine compute
end module allocatable_arena_nested_01_mod

program allocatable_arena_nested_01
    use allocatable_arena_nested_01_mod, only: compute
    implicit none
    real(8) :: x(10), s
    integer :: i
    do i = 1, 10
        x(i) = real(i, 8)
    end do
    call compute(10, x, s)
    ! maxloc = 10 -> tmp1(10) = 20; sum(tmp2) = sum(2..11) = 65 -> total 85
    if (abs(s - 85.0d0) > 1.0d-12) error stop 1
    print *, s
end program allocatable_arena_nested_01
