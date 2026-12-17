! An OpenMP THREADPRIVATE directive names a variable that has the save
! attribute from any statement of the specification part, before or after
! the directive: a bare SAVE statement, a SAVE statement naming it or a DATA
! statement. Each thread keeps its own copy.
module openmp_threadprivate_04_mod
    implicit none

contains

    ! Saved by its initialization and by a bare SAVE statement.
    subroutine bare_save_init(set, v)
        logical, intent(in) :: set
        integer, intent(inout) :: v
        integer :: x = 5
        save
        !$omp threadprivate(x)
        if (set) then
            x = v
        else
            v = x
        end if
    end subroutine bare_save_init

    ! Saved by a bare SAVE statement after the directive.
    subroutine bare_save_after(set, v)
        logical, intent(in) :: set
        integer, intent(inout) :: v
        integer :: x
        !$omp threadprivate(x)
        save
        if (set) then
            x = v
        else
            v = x
        end if
    end subroutine bare_save_after

    ! Saved by a SAVE statement after the directive.
    subroutine save_stmt_after(set, v)
        logical, intent(in) :: set
        integer, intent(inout) :: v
        integer :: x
        !$omp threadprivate(x)
        save x
        if (set) then
            x = v
        else
            v = x
        end if
    end subroutine save_stmt_after

    ! Saved by DATA statements, which give every copy its initial value
    ! once.
    subroutine data_init(set, v)
        logical, intent(in) :: set
        integer, intent(inout) :: v
        integer :: x, a(3), i
        !$omp threadprivate(x, a)
        data x /7/
        data (a(i), i = 1, 3) /1, 2, 3/
        if (set) then
            x = v
            a = v
        else
            v = x + 10*sum(a)
        end if
    end subroutine data_init

end module openmp_threadprivate_04_mod

program openmp_threadprivate_04
    use omp_lib, only: omp_get_thread_num
    use openmp_threadprivate_04_mod, only: bare_save_init, bare_save_after, &
        save_stmt_after, data_init
    implicit none
    ! A variable of the main program saved by a bare SAVE statement.
    integer :: cnt
    integer :: tid, v, nbad
    save
    !$omp threadprivate(cnt)

    nbad = 0
    !$omp parallel num_threads(4) private(tid, v) reduction(+:nbad)
    tid = omp_get_thread_num()
    call bare_save_init(.false., v)
    if (v /= 5) nbad = nbad + 1
    call data_init(.false., v)
    if (v /= 67) nbad = nbad + 1
    cnt = 100 + tid
    v = 10 + tid
    call bare_save_init(.true., v)
    v = 20 + tid
    call bare_save_after(.true., v)
    v = 30 + tid
    call save_stmt_after(.true., v)
    v = 40 + tid
    call data_init(.true., v)
    !$omp barrier
    if (cnt /= 100 + tid) nbad = nbad + 1
    call bare_save_init(.false., v)
    if (v /= 10 + tid) nbad = nbad + 1
    call bare_save_after(.false., v)
    if (v /= 20 + tid) nbad = nbad + 1
    call save_stmt_after(.false., v)
    if (v /= 30 + tid) nbad = nbad + 1
    call data_init(.false., v)
    if (v /= 31*(40 + tid)) nbad = nbad + 1
    !$omp end parallel

    print *, "nbad", nbad
    if (nbad /= 0) error stop
    ! The main thread keeps its copies after the region.
    if (cnt /= 100) error stop
    call bare_save_init(.false., v)
    if (v /= 10) error stop
    call data_init(.false., v)
    if (v /= 31*40) error stop
    print *, "ok"
end program openmp_threadprivate_04
