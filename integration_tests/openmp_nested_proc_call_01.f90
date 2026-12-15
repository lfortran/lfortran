module openmp_nested_proc_call_01_mod
    implicit none
contains
    subroutine run_parallel(n, results)
        integer, intent(in) :: n
        integer, intent(out) :: results(n)
        integer :: host_scale, i
        integer, allocatable :: data(:)

        host_scale = 10
        allocate(data(2 * n))
        do i = 1, 2 * n
            data(i) = i
        end do
        results = 0

        !$omp parallel do default(none) shared(n, results)
        do i = 1, n
            call compute_item(i, results(i))
        end do
        !$omp end parallel do
    contains
        subroutine compute_item(idx, out_val)
            integer, intent(in) :: idx
            integer, intent(out) :: out_val
            integer :: lo, hi

            lo = 2 * idx - 1
            hi = 2 * idx
            if (check_slice(data(lo:hi), idx)) then
                out_val = sum_slice(data(lo:hi))
            else
                out_val = -1
            end if
        end subroutine compute_item

        logical function check_slice(slice, idx) result(ok)
            integer, intent(in) :: slice(:)
            integer, intent(in) :: idx
            ok = (size(slice) == 2 .and. slice(1) == 2 * idx - 1 .and. host_scale == 10)
        end function check_slice

        integer function sum_slice(slice) result(total)
            integer, intent(in) :: slice(:)
            total = (slice(1) + slice(2)) * host_scale
        end function sum_slice
    end subroutine run_parallel
end module openmp_nested_proc_call_01_mod

program openmp_nested_proc_call_01
    use openmp_nested_proc_call_01_mod, only: run_parallel
    implicit none
    integer, parameter :: n = 8
    integer :: results(n), i, expected

    call run_parallel(n, results)
    do i = 1, n
        expected = ((2 * i - 1) + (2 * i)) * 10
        if (results(i) /= expected) error stop 1
    end do
    print *, "ok"
end program openmp_nested_proc_call_01
