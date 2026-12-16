module openmp_flush_01_mod
    implicit none
    integer, pointer :: shared_p => null()
    integer :: mod_val = 0
contains
    subroutine do_orphaned_flush(val)
        integer, target, intent(in) :: val
!$omp barrier
!$omp master
        shared_p => val
        mod_val = val + 1
!$omp flush(shared_p, mod_val)
!$omp end master
!$omp barrier
!$omp flush
    end subroutine do_orphaned_flush
end module openmp_flush_01_mod

program openmp_flush_01
    use openmp_flush_01_mod
    implicit none
    integer, target :: val
    integer :: a, b, shared_sum

    ! Bare flush and list flush outside parallel region
    a = 10
    b = 20
!$omp flush
!$omp flush(a)
!$omp flush (a, b)
!$omp flush seq_cst
    if (a /= 10 .or. b /= 20) error stop

    ! Flush inside parallel region (bare and with variable list)
    shared_sum = 0
!$omp parallel shared(shared_sum, a, b)
!$omp master
    shared_sum = a + b
!$omp flush(shared_sum)
!$omp end master
!$omp barrier
!$omp flush (shared_sum, a)
    if (shared_sum /= 30) error stop
!$omp flush
!$omp end parallel

    ! Orphaned barrier, master, and flush inside module subroutine
    val = 42
!$omp parallel
    call do_orphaned_flush(val)
!$omp end parallel

    ! Flush of use-associated variables
!$omp flush(shared_p, mod_val)
    if (.not. associated(shared_p)) error stop
    if (shared_p /= 42) error stop
    if (mod_val /= 43) error stop
    print *, shared_p, mod_val, shared_sum
end program openmp_flush_01
