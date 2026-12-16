module openmp_strided_assumed_shape_01_mod
    implicit none
contains

    subroutine sum_1d(x, s)
        integer, intent(in) :: x(:)
        integer, intent(out) :: s
        integer :: i
        s = 0
        !$omp parallel do default(none) private(i) shared(x) reduction(+:s) num_threads(4)
        do i = 1, size(x)
            s = s + x(i)
        end do
        !$omp end parallel do
    end subroutine

    subroutine write_1d(x, base)
        integer, intent(inout) :: x(:)
        integer, intent(in) :: base
        integer :: i
        !$omp parallel do default(none) private(i) shared(x, base) num_threads(4)
        do i = 1, size(x)
            x(i) = base + i
        end do
        !$omp end parallel do
    end subroutine

    subroutine write_3d_slice(arr)
        real(8), intent(inout) :: arr(:, :, :)
        integer :: i, j
        !$omp parallel do default(none) private(i, j) shared(arr) num_threads(4)
        do i = 1, size(arr, 1)
            do j = 1, size(arr, 2)
                arr(i, j, 1) = real(10*i + j, 8)
            end do
        end do
        !$omp end parallel do
    end subroutine

    subroutine write_optional_1d(has_arr, arr, out_sum)
        logical, intent(in) :: has_arr
        integer, intent(inout), optional :: arr(:)
        integer, intent(out) :: out_sum
        integer :: i, n
        out_sum = 0
        if (has_arr) then
            n = size(arr)
        else
            n = 4
        end if
        !$omp parallel do default(none) private(i) shared(has_arr, arr, n) reduction(+:out_sum) num_threads(4)
        do i = 1, n
            if (has_arr) then
                arr(i) = arr(i) * 2
                out_sum = out_sum + arr(i)
            else
                out_sum = out_sum + i
            end if
        end do
        !$omp end parallel do
    end subroutine

end module

program openmp_strided_assumed_shape_01
    use openmp_strided_assumed_shape_01_mod
    implicit none

    integer, target :: t(20)
    integer, pointer :: p(:)
    integer :: m(3, 8)
    integer :: rev(8)
    real(8) :: big(3, 4, 4, 2)
    integer :: i, j, s

    ! 1. 1D strided section a(1:20:2) and strided pointer p => t(2:20:2)
    do i = 1, 20
        t(i) = i
    end do
    call sum_1d(t(1:20:2), s)
    if (s /= 100) error stop 1

    p => t(2:20:2)
    call sum_1d(p, s)
    if (s /= 110) error stop 2

    ! 2. 2D row slice m(2, :) (stride 3 along dim 1)
    m = 0
    call write_1d(m(2, :), 100)
    do j = 1, 8
        if (m(1, j) /= 0) error stop 3
        if (m(2, j) /= 100 + j) error stop 4
        if (m(3, j) /= 0) error stop 5
    end do

    ! 3. 3D slice of a 4D array big(2, :, :, :) (stride 3 along dim 1)
    big = 0.0d0
    call write_3d_slice(big(2, :, :, :))
    do i = 1, 4
        do j = 1, 4
            if (abs(big(2, i, j, 1) - real(10*i + j, 8)) > 1.0d-12) error stop 6
            if (abs(big(2, i, j, 2)) > 1.0d-12) error stop 7
            if (abs(big(1, i, j, 1)) > 1.0d-12) error stop 8
            if (abs(big(3, i, j, 1)) > 1.0d-12) error stop 9
        end do
    end do

    ! 4. Negative stride rev(8:1:-1)
    rev = 0
    call write_1d(rev(8:1:-1), 10)
    do i = 1, 8
        if (rev(i) /= 10 + (9 - i)) error stop 10
    end do
    call sum_1d(rev(8:2:-2), s)
    ! rev(8)=11, rev(6)=13, rev(4)=15, rev(2)=17 => sum = 56
    if (s /= 56) error stop 11

    ! 5. Optional assumed-shape dummy: present (strided) and absent
    do i = 1, 8
        rev(i) = i
    end do
    call write_optional_1d(.true., rev(1:8:2), s)
    ! rev(1,3,5,7) doubled -> 2,6,10,14 => sum = 32; rev(2,4,6,8) unchanged
    if (s /= 32) error stop 12
    if (rev(1) /= 2 .or. rev(2) /= 2 .or. rev(3) /= 6 .or. rev(4) /= 4) error stop 13
    if (rev(5) /= 10 .or. rev(6) /= 6 .or. rev(7) /= 14 .or. rev(8) /= 8) error stop 14

    call write_optional_1d(.false., out_sum=s)
    if (s /= 10) error stop 15

    print *, "ok"
end program
