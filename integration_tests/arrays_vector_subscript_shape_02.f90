module arrays_vector_subscript_shape_02_mod
    implicit none
    integer, parameter :: dp = kind(1.0d0)
contains
    function scale_mat(a) result(res)
        real(dp), intent(in) :: a(:, :)
        real(dp) :: res(size(a, 1), size(a, 2))
        res = 2.0_dp * a
    end function scale_mat

    function diag_vec(a) result(res)
        real(dp), intent(in) :: a(:, :)
        real(dp) :: res(size(a, 1))
        integer :: i
        do i = 1, size(a, 1)
            res(i) = a(i, i)
        end do
    end function diag_vec

    function twice(arr) result(r)
        integer, intent(in) :: arr(:)
        integer :: r(size(arr))
        r = 2 * arr
    end function twice
end module arrays_vector_subscript_shape_02_mod

program arrays_vector_subscript_shape_02
    use arrays_vector_subscript_shape_02_mod
    implicit none
    real(dp), allocatable, target :: omegas_p(:, :)
    real(dp), pointer :: ptr(:, :)
    real(dp), allocatable :: r2(:, :), r1(:), sub2(:, :), sub_mix(:, :)
    integer, allocatable :: other(:), b(:), k(:), t(:, :), res_nested(:)
    integer :: self(2)
    integer :: i, j

    allocate(omegas_p(4, 4))
    do j = 1, 4
        do i = 1, 4
            omegas_p(i, j) = real(i + 10 * j, dp)
        end do
    end do

    allocate(other(3), r2(3, 3), r1(3), sub2(3, 3), sub_mix(2, 3))
    other = [1, 3, 4]
    self = [2, 4]

    ! 1. Allocatable 2D array with allocatable vector subscripts passed to
    !    functions with automatic array return types.
    r2 = scale_mat(omegas_p(other, other))
    if (size(r2, 1) /= 3 .or. size(r2, 2) /= 3) error stop 1
    if (abs(r2(1, 1) - 22.0_dp) > 1.0e-12_dp) error stop 2
    if (abs(r2(2, 1) - 26.0_dp) > 1.0e-12_dp) error stop 3
    if (abs(r2(2, 3) - 86.0_dp) > 1.0e-12_dp) error stop 4
    if (abs(r2(3, 3) - 88.0_dp) > 1.0e-12_dp) error stop 5

    r1 = diag_vec(omegas_p(other, other))
    if (size(r1) /= 3) error stop 6
    if (abs(r1(1) - 11.0_dp) > 1.0e-12_dp) error stop 7
    if (abs(r1(2) - 33.0_dp) > 1.0e-12_dp) error stop 8
    if (abs(r1(3) - 44.0_dp) > 1.0e-12_dp) error stop 9

    ! 2. Direct assignments of vector-subscripted allocatable arrays.
    sub2 = omegas_p(other, other)
    if (abs(sub2(1, 2) - 31.0_dp) > 1.0e-12_dp) error stop 10
    if (abs(sub2(3, 2) - 34.0_dp) > 1.0e-12_dp) error stop 11

    sub_mix = omegas_p(self, other)
    if (abs(sub_mix(1, 1) - 12.0_dp) > 1.0e-12_dp) error stop 12
    if (abs(sub_mix(2, 3) - 44.0_dp) > 1.0e-12_dp) error stop 13

    ! 3. Nested allocatable vector subscripts passed to an automatic-result function.
    allocate(b(4), k(4), t(4, 1), res_nested(4))
    b = [10, 20, 30, 40]
    k = [4, 3, 2, 1]
    t(:, 1) = [1, 2, 3, 4]
    res_nested = twice(b(k(t(:, 1))))
    if (any(res_nested /= [80, 60, 40, 20])) error stop 14

    ! 4. Pointer array with vector subscripts passed to an automatic-result function.
    ptr => omegas_p
    r2 = scale_mat(ptr(other, other))
    if (abs(r2(1, 1) - 22.0_dp) > 1.0e-12_dp) error stop 15
    if (abs(r2(3, 3) - 88.0_dp) > 1.0e-12_dp) error stop 16

    print *, "ok"
end program arrays_vector_subscript_shape_02
