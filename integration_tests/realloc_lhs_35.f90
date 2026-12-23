module realloc_lhs_35_mod
    implicit none
contains
    function f_prod(cells) result(res)
        integer, dimension(3), intent(in) :: cells
        real(8), dimension(3, product(cells)) :: res
        integer :: i, j
        do j = 1, product(cells)
            do i = 1, 3
                res(i, j) = dble(i + 10 * j)
            end do
        end do
    end function f_prod

    function f_sum(cells) result(res)
        integer, dimension(3), intent(in) :: cells
        real(8), dimension(2, sum(cells)) :: res
        integer :: i, j
        do j = 1, sum(cells)
            do i = 1, 2
                res(i, j) = dble(i * 100 + j)
            end do
        end do
    end function f_sum
end module realloc_lhs_35_mod

program realloc_lhs_35
    use realloc_lhs_35_mod
    implicit none

    integer :: c(3)
    integer, allocatable :: ca(:)
    real(8), allocatable :: r(:,:)
    real(8) :: r_fixed(3, 24)
    integer :: i, j

    ! Fixed-size actual argument with product(cells)
    c = [2, 3, 4]
    r = f_prod(c)
    if (any(shape(r) /= [3, 24])) error stop 1
    do j = 1, 24
        do i = 1, 3
            if (abs(r(i, j) - dble(i + 10 * j)) > 1.0d-12) error stop 2
        end do
    end do

    ! Non-allocatable LHS with fixed-size actual
    r_fixed = f_prod(c)
    if (abs(r_fixed(3, 24) - 243.0d0) > 1.0d-12) error stop 3

    ! Allocatable actual argument with product(cells)
    ca = [2, 2, 3]
    r = f_prod(ca)
    if (any(shape(r) /= [3, 12])) error stop 4
    do j = 1, 12
        do i = 1, 3
            if (abs(r(i, j) - dble(i + 10 * j)) > 1.0d-12) error stop 5
        end do
    end do

    ! Fixed-size actual argument with sum(cells)
    r = f_sum(c)
    if (any(shape(r) /= [2, 9])) error stop 6
    do j = 1, 9
        do i = 1, 2
            if (abs(r(i, j) - dble(i * 100 + j)) > 1.0d-12) error stop 7
        end do
    end do

    ! Allocatable actual argument with sum(cells)
    r = f_sum(ca)
    if (any(shape(r) /= [2, 7])) error stop 8
    do j = 1, 7
        do i = 1, 2
            if (abs(r(i, j) - dble(i * 100 + j)) > 1.0d-12) error stop 9
        end do
    end do
end program realloc_lhs_35
