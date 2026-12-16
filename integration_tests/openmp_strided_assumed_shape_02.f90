module openmp_strided_assumed_shape_02_mod
    implicit none

    type :: item_t
        integer :: val = 0
        real, pointer :: p(:,:) => null()
    end type

    type :: pair_t
        integer :: a = 0
        integer :: b = 0
    end type

contains

    subroutine read_1d_items(arr, res)
        type(item_t), dimension(:), intent(in) :: arr
        integer, dimension(:), intent(out) :: res
        integer :: i
        !$omp parallel do default(none) private(i) shared(arr, res) num_threads(4)
        do i = 1, size(arr)
            res(i) = arr(i)%val
        end do
        !$omp end parallel do
    end subroutine

    subroutine caller_1d_items(mat, res)
        type(item_t), dimension(:,:), intent(in) :: mat
        integer, dimension(:), intent(out) :: res
        call read_1d_items(mat(1, :), res)
    end subroutine

    subroutine write_1d_items(arr, base)
        type(item_t), dimension(:), intent(inout) :: arr
        integer, intent(in) :: base
        integer :: i
        !$omp parallel do default(none) private(i) shared(arr, base) num_threads(4)
        do i = 1, size(arr)
            arr(i)%val = base + i
        end do
        !$omp end parallel do
    end subroutine

    subroutine write_2d_slice(arr)
        type(item_t), dimension(:,:), intent(inout) :: arr
        integer :: i, j
        !$omp parallel do default(none) private(i, j) shared(arr) num_threads(4)
        do i = 1, size(arr, 1)
            do j = 1, size(arr, 2)
                arr(i, j)%val = 100 * i + j
            end do
        end do
        !$omp end parallel do
    end subroutine

    subroutine read_1d_non1_lbound(arr, lb, res)
        integer, intent(in) :: lb
        type(item_t), dimension(lb:), intent(in) :: arr
        integer, dimension(:), intent(out) :: res
        integer :: i
        !$omp parallel do default(none) private(i) shared(arr, lb, res) num_threads(4)
        do i = lb, ubound(arr, 1)
            res(i - lb + 1) = arr(i)%val
        end do
        !$omp end parallel do
    end subroutine

    subroutine update_optional_1d(has_arr, arr, out_sum)
        logical, intent(in) :: has_arr
        type(item_t), dimension(:), intent(inout), optional :: arr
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
                arr(i)%val = arr(i)%val * 2
                out_sum = out_sum + arr(i)%val
            else
                out_sum = out_sum + i
            end if
        end do
        !$omp end parallel do
    end subroutine

    subroutine read_firstprivate_pairs(arr, res)
        type(pair_t), dimension(:), intent(in) :: arr
        integer, dimension(:), intent(out) :: res
        integer :: i
        !$omp parallel do default(none) private(i) firstprivate(arr) shared(res) num_threads(4)
        do i = 1, size(arr)
            res(i) = arr(i)%a + arr(i)%b
        end do
        !$omp end parallel do
    end subroutine

    subroutine sum_task_items(arr, out_sum)
        type(item_t), dimension(:), intent(in) :: arr
        integer, intent(out) :: out_sum
        integer :: s
        s = 0
        !$omp parallel num_threads(2)
        !$omp single
        !$omp task shared(arr, s)
        s = sum(arr%val)
        !$omp end task
        !$omp taskwait
        !$omp end single
        !$omp end parallel
        out_sum = s
    end subroutine

end module

program openmp_strided_assumed_shape_02
    use openmp_strided_assumed_shape_02_mod
    implicit none

    type(item_t), allocatable, target :: mat(:,:)
    type(item_t), pointer :: ptr(:)
    type(item_t) :: vec(8)
    type(item_t) :: mat3(3, 4, 2)
    type(pair_t) :: pairs(2, 3)
    integer :: res3(3), res4(4)
    integer :: i, j, s

    ! 1. 2D row slice of allocatable derived-type array (with pointer component)
    allocate(mat(2, 3))
    mat(1, 1)%val = 11; mat(2, 1)%val = 21
    mat(1, 2)%val = 12; mat(2, 2)%val = 22
    mat(1, 3)%val = 13; mat(2, 3)%val = 23
    call caller_1d_items(mat, res3)
    if (any(res3 /= [11, 12, 13])) error stop 1

    ! 2. Strided derived-type pointer array shared directly in OpenMP region
    ptr => mat(2, :)
    res3 = 0
    !$omp parallel do default(none) private(i) shared(ptr, res3) num_threads(4)
    do i = 1, size(ptr)
        res3(i) = ptr(i)%val
    end do
    !$omp end parallel do
    if (any(res3 /= [21, 22, 23])) error stop 2

    ! 3. 1D strided section (positive and negative stride) with intent(inout)
    do i = 1, 8
        vec(i)%val = 0
    end do
    call write_1d_items(vec(1:8:2), 10)
    if (vec(1)%val /= 11 .or. vec(2)%val /= 0 .or. vec(3)%val /= 12 .or. vec(4)%val /= 0) error stop 3
    if (vec(5)%val /= 13 .or. vec(6)%val /= 0 .or. vec(7)%val /= 14 .or. vec(8)%val /= 0) error stop 4

    call write_1d_items(vec(8:2:-2), 20)
    if (vec(8)%val /= 21 .or. vec(6)%val /= 22 .or. vec(4)%val /= 23 .or. vec(2)%val /= 24) error stop 5

    ! 4. 2D strided slice of 3D derived-type array
    do i = 1, 3
        do j = 1, 4
            mat3(i, j, 1)%val = 0
            mat3(i, j, 2)%val = 0
        end do
    end do
    call write_2d_slice(mat3(2, :, :))
    do i = 1, 4
        do j = 1, 2
            if (mat3(2, i, j)%val /= 100 * i + j) error stop 6
            if (mat3(1, i, j)%val /= 0) error stop 7
            if (mat3(3, i, j)%val /= 0) error stop 8
        end do
    end do

    ! 5. Non-1 lower bound on strided assumed-shape dummy
    res4 = 0
    call read_1d_non1_lbound(vec(1:8:2), 0, res4)
    if (any(res4 /= [11, 12, 13, 14])) error stop 9
    res4 = 0
    call read_1d_non1_lbound(vec(8:2:-2), -2, res4)
    if (any(res4 /= [21, 22, 23, 24])) error stop 10

    ! 6. Optional assumed-shape derived-type dummy: present (strided) and absent
    do i = 1, 8
        vec(i)%val = i
    end do
    call update_optional_1d(.true., vec(1:8:2), s)
    ! vec(1,3,5,7) doubled -> 2,6,10,14 => sum = 32; vec(2,4,6,8) unchanged
    if (s /= 32) error stop 11
    if (vec(1)%val /= 2 .or. vec(2)%val /= 2 .or. vec(3)%val /= 6 .or. vec(4)%val /= 4) error stop 12
    if (vec(5)%val /= 10 .or. vec(6)%val /= 6 .or. vec(7)%val /= 14 .or. vec(8)%val /= 8) error stop 13

    call update_optional_1d(.false., out_sum=s)
    if (s /= 10) error stop 14

    ! 7. firstprivate strided assumed-shape derived-type dummy
    pairs(1, 1) = pair_t(1, 10); pairs(2, 1) = pair_t(99, 99)
    pairs(1, 2) = pair_t(2, 20); pairs(2, 2) = pair_t(99, 99)
    pairs(1, 3) = pair_t(3, 30); pairs(2, 3) = pair_t(99, 99)
    res3 = 0
    call read_firstprivate_pairs(pairs(1, :), res3)
    if (any(res3 /= [11, 22, 33])) error stop 15

    ! 8. Contiguous derived-type assumed-shape dummy in an OpenMP task
    call sum_task_items(vec, s)
    if (s /= 52) error stop 16

    print *, "ok"
end program
