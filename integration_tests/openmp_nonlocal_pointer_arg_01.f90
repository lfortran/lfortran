module openmp_nonlocal_pointer_arg_01_mod
    implicit none
    integer, dimension(:), contiguous, pointer, save :: mod_arr => null()
contains
    subroutine driver()
        integer, contiguous, pointer :: res(:)
        integer :: s
        allocate(mod_arr(4))
        mod_arr = [10, 20, 30, 40]
        call worker(mod_arr, res)
        if (any(res /= [10, 20, 30, 40])) error stop 1
        s = sum_worker(mod_arr)
        if (s /= 100) error stop 2
        deallocate(mod_arr, res)
    end subroutine driver

    subroutine worker(arr, out_arr)
        integer, dimension(:), intent(in), contiguous, pointer :: arr
        integer, dimension(:), intent(out), contiguous, pointer :: out_arr
        integer :: i, n
        n = size(arr)
        allocate(out_arr(n))
!$omp parallel do default(none) shared(n, arr, out_arr) private(i)
        do i = 1, n
            out_arr(i) = arr(i)
        end do
!$omp end parallel do
    end subroutine worker

    function sum_worker(arr) result(total)
        integer, dimension(:), intent(in), contiguous, pointer :: arr
        integer :: i, n, total
        n = size(arr)
        total = 0
!$omp parallel do default(none) shared(n, arr) private(i) reduction(+:total)
        do i = 1, n
            total = total + arr(i)
        end do
!$omp end parallel do
    end function sum_worker
end module openmp_nonlocal_pointer_arg_01_mod

program openmp_nonlocal_pointer_arg_01
    use openmp_nonlocal_pointer_arg_01_mod
    implicit none
    integer, pointer :: host_arr(:)

    call driver()

    allocate(host_arr(4))
    host_arr = 0
    call host_driver()
    if (any(host_arr /= [2, 4, 6, 8])) error stop 3
    deallocate(host_arr)
contains
    subroutine host_driver()
        call host_worker(host_arr)
    end subroutine host_driver

    subroutine host_worker(arr)
        integer, pointer :: arr(:)
        integer :: i, n
        n = size(arr)
!$omp parallel do default(none) shared(n, arr) private(i)
        do i = 1, n
            arr(i) = 2 * i
        end do
!$omp end parallel do
    end subroutine host_worker
end program openmp_nonlocal_pointer_arg_01
