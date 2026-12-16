program openmp_140
! User variables named `data`, `tdata`, `task_data`, `task_data_ptr` must not
! collide with compiler-generated parameters/locals in outlined OpenMP regions.
implicit none

call test_parallel_scalar()
call test_parallel_do_array()
call test_task_vars()
call test_teams_vars()

print *, "ok"

contains

subroutine test_parallel_scalar()
    integer :: data, tdata
    data = 42
    tdata = 7
    !$omp parallel default(none) shared(data, tdata)
    if (data /= 42) error stop 1
    if (tdata /= 7) error stop 2
    !$omp end parallel
end subroutine test_parallel_scalar

subroutine test_parallel_do_array()
    integer :: data(4), tdata(4), i
    data = 0
    tdata = 0
    !$omp parallel do default(none) shared(data, tdata) private(i)
    do i = 1, 4
        data(i) = i
        tdata(i) = 10 * i
    end do
    !$omp end parallel do
    if (sum(data) /= 10) error stop 3
    if (sum(tdata) /= 100) error stop 4
end subroutine test_parallel_do_array

subroutine test_task_vars()
    integer :: task_data, task_data_ptr
    task_data = 11
    task_data_ptr = 22
    !$omp parallel default(none) shared(task_data, task_data_ptr)
    !$omp single
    !$omp task shared(task_data, task_data_ptr)
    if (task_data /= 11) error stop 5
    if (task_data_ptr /= 22) error stop 6
    !$omp end task
    !$omp taskwait
    !$omp end single
    !$omp end parallel
end subroutine test_task_vars

subroutine test_teams_vars()
    integer :: data, tdata
    data = 99
    tdata = 88
    !$omp teams num_teams(2) shared(data, tdata)
    if (data /= 99) error stop 7
    if (tdata /= 88) error stop 8
    !$omp end teams
end subroutine test_teams_vars

end program openmp_140
