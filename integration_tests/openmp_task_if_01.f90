module openmp_task_if_01_mod
    implicit none
contains
    recursive integer function fib(n) result(r)
        integer, intent(in) :: n
        integer :: a, b, n_local
        if (n < 2) then
            r = n
            return
        end if
        n_local = n
!$omp task shared(a) firstprivate(n_local) if(n_local > 10)
        a = fib(n_local - 1)
!$omp end task
!$omp task shared(b) firstprivate(n_local) if(n_local > 10)
        b = fib(n_local - 2)
!$omp end task
!$omp taskwait
        r = a + b
    end function fib
end module openmp_task_if_01_mod

program openmp_task_if_01
    use openmp_task_if_01_mod
    implicit none

    integer :: a, b, fp_val, r, threshold, arr(4), i
    logical :: flag, inner_flag
    logical(kind=1) :: flag1
    logical(kind=8) :: flag8

    ! 1. Constant if(.true.) and if(.false.)
    a = 0
    b = 0
!$omp parallel shared(a, b)
!$omp single
!$omp task shared(a) if(.true.)
    a = 1
!$omp end task
!$omp task shared(b) if(.false.)
    b = 2
!$omp end task
!$omp taskwait
!$omp end single
!$omp end parallel
    if (a /= 1 .or. b /= 2) error stop 1

    ! 2. Undeferred task guarantee: if(.false.) finishes before returning,
    !    even without a taskwait
    a = 0
!$omp parallel shared(a)
!$omp single
!$omp task shared(a) if(.false.)
    a = 42
!$omp end task
    if (a /= 42) error stop 2
!$omp end single
!$omp end parallel

    ! 3. Runtime logical expression referencing enclosing scope variables
    !    inside an outlined parallel region
    flag = .true.
    threshold = 3
    a = 0
    b = 0
!$omp parallel shared(a, b, flag, threshold)
!$omp single
!$omp task shared(a) if(flag .and. (threshold > 1))
    a = 10
!$omp end task
!$omp task shared(b) if(.not. flag)
    b = 20
!$omp end task
    if (b /= 20) error stop 3
!$omp taskwait
!$omp end single
!$omp end parallel
    if (a /= 10 .or. b /= 20) error stop 4

    ! 4. OpenMP 4.5+ directive-name-modifier: if(task: expr)
    flag = .false.
    a = 0
    b = 0
!$omp parallel shared(a, b, flag)
!$omp single
!$omp task shared(a) if(task: .true.)
    a = 100
!$omp end task
!$omp task shared(b) if(task: flag)
    b = 200
!$omp end task
    if (b /= 200) error stop 5
!$omp taskwait
!$omp end single
!$omp end parallel
    if (a /= 100 .or. b /= 200) error stop 6

    ! 5. default(none) where condition variable is not used in task body
    flag = .true.
    a = 0
!$omp parallel shared(a, flag)
!$omp single
!$omp task default(none) shared(a) if(flag)
    a = 7
!$omp end task
!$omp taskwait
!$omp end single
!$omp end parallel
    if (a /= 7) error stop 7

    ! 6. firstprivate with both if(.false.) and if(.true.) does not mutate caller
    fp_val = 5
    a = 0
    b = 0
!$omp parallel shared(a, b, fp_val)
!$omp single
!$omp task shared(a) firstprivate(fp_val) if(.false.)
    fp_val = fp_val + 10
    a = fp_val
!$omp end task
!$omp task shared(b) firstprivate(fp_val) if(.true.)
    fp_val = fp_val + 20
    b = fp_val
!$omp end task
!$omp taskwait
!$omp end single
!$omp end parallel
    if (fp_val /= 5 .or. a /= 15 .or. b /= 25) error stop 8

    ! 7. Non-default logical kinds in if(...)
    flag1 = .false._1
    flag8 = .true._8
    a = 0
    b = 0
!$omp parallel shared(a, b, flag1, flag8)
!$omp single
!$omp task shared(a) if(flag1)
    a = 3
!$omp end task
    if (a /= 3) error stop 9
!$omp task shared(b) if(flag8)
    b = 4
!$omp end task
!$omp taskwait
!$omp end single
!$omp end parallel
    if (a /= 3 .or. b /= 4) error stop 10

    ! 8. Nested task with if(...) inside another task with if(...)
    flag = .true.
    inner_flag = .false.
    a = 0
!$omp parallel shared(a, flag, inner_flag)
!$omp single
!$omp task shared(a, inner_flag) if(flag)
!$omp task shared(a) if(inner_flag)
    a = 99
!$omp end task
    if (a /= 99) error stop 11
!$omp end task
!$omp taskwait
!$omp end single
!$omp end parallel
    if (a /= 99) error stop 12

    ! 9. Task inside a loop with loop-dependent if(...)
    arr = 0
!$omp parallel shared(arr) private(i)
!$omp single
    do i = 1, 4
!$omp task shared(arr) firstprivate(i) if(i > 2)
        arr(i) = i * 10
!$omp end task
    end do
!$omp taskwait
!$omp end single
!$omp end parallel
    do i = 1, 4
        if (arr(i) /= i * 10) error stop 13
    end do

    ! 10. Recursive tasks with threshold cutoff (if(n_local > 10))
    r = 0
!$omp parallel shared(r)
!$omp single
    r = fib(15)
!$omp end single
!$omp end parallel
    if (r /= 610) error stop 14

    print *, "ok"
end program openmp_task_if_01
