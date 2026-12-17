! Each thread has its own copy of a threadprivate named common block, which
! every program unit that declares the block and the directive sees.
module openmp_threadprivate_03_mod
    implicit none
    integer :: m
    real(8) :: x
    common /mblk/ x, m
    !$omp threadprivate(/mblk/)
end module openmp_threadprivate_03_mod

! Another program unit with its own view of the block.
subroutine check_blk(tid, nbad)
    implicit none
    integer, intent(in) :: tid
    integer, intent(inout) :: nbad
    integer :: c
    real(8) :: d
    integer :: e(3)
    common /blk/ d, c, e
    !$omp threadprivate(/blk/)
    if (c /= tid) nbad = nbad + 1
    if (d /= 10.5d0*tid) nbad = nbad + 1
    if (any(e /= [tid, 2*tid, 3*tid])) nbad = nbad + 1
end subroutine check_blk

! A parallel region of a procedure that declares the block.
subroutine region_in_subroutine(nbad)
    use omp_lib, only: omp_get_thread_num
    implicit none
    integer, intent(inout) :: nbad
    integer :: k
    logical :: flag
    common /blk2/ k, flag
    !$omp threadprivate(/blk2/)
    integer :: tid
    !$omp parallel num_threads(4) private(tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    k = 100 + tid
    flag = mod(tid, 2) == 0
    !$omp barrier
    if (k /= 100 + tid) nbad = nbad + 1
    if (flag .neqv. (mod(tid, 2) == 0)) nbad = nbad + 1
    !$omp end parallel
end subroutine region_in_subroutine

program openmp_threadprivate_03
    use omp_lib, only: omp_get_thread_num, omp_set_dynamic
    use openmp_threadprivate_03_mod, only: m, x
    implicit none
    interface
        subroutine check_blk(tid, nbad)
            integer, intent(in) :: tid
            integer, intent(inout) :: nbad
        end subroutine check_blk
        subroutine region_in_subroutine(nbad)
            integer, intent(inout) :: nbad
        end subroutine region_in_subroutine
    end interface
    integer :: c
    real(8) :: d
    integer :: e(3)
    common /blk/ d, c, e
    !$omp threadprivate(/blk/)
    integer :: nbad, tid

    call omp_set_dynamic(.false.)
    nbad = 0
    !$omp parallel num_threads(4) private(tid) reduction(+:nbad)
    tid = omp_get_thread_num()
    c = tid
    d = 10.5d0*tid
    e = [tid, 2*tid, 3*tid]
    m = 7*tid
    x = 0.25d0*tid
    !$omp barrier
    if (c /= tid) nbad = nbad + 1
    if (d /= 10.5d0*tid) nbad = nbad + 1
    if (any(e /= [tid, 2*tid, 3*tid])) nbad = nbad + 1
    if (m /= 7*tid .or. x /= 0.25d0*tid) nbad = nbad + 1
    call check_blk(tid, nbad)
    !$omp end parallel
    print '(a,i0)', 'threads that lost their value: ', nbad
    if (nbad /= 0) error stop
    ! The initial thread keeps its own copy after the region.
    if (c /= 0 .or. d /= 0.0d0 .or. any(e /= 0)) error stop
    if (m /= 0 .or. x /= 0.0d0) error stop
    call check_blk(0, nbad)
    if (nbad /= 0) error stop

    call region_in_subroutine(nbad)
    print '(a,i0)', 'threads that lost their value: ', nbad
    if (nbad /= 0) error stop
end program openmp_threadprivate_03
