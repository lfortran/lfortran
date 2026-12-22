module omp_lib
    integer, parameter :: user_omp_val = 77
end module omp_lib

program modules_use_nature_02
    implicit none
    call test_intrinsic_omp()
    call test_nonintrinsic_omp()
    call test_unspecified_omp()
    call test_block_scopes()
    print *, "ok"
contains
    subroutine test_intrinsic_omp()
        use, intrinsic :: omp_lib, only: omp_sched_static
        if (omp_sched_static /= 1) error stop 1
    end subroutine test_intrinsic_omp

    subroutine test_nonintrinsic_omp()
        use, non_intrinsic :: omp_lib, only: user_omp_val
        if (user_omp_val /= 77) error stop 2
    end subroutine test_nonintrinsic_omp

    subroutine test_unspecified_omp()
        use :: omp_lib, only: user_omp_val
        if (user_omp_val /= 77) error stop 3
    end subroutine test_unspecified_omp

    subroutine test_block_scopes()
        block
            use, intrinsic :: omp_lib, only: omp_sched_dynamic
            if (omp_sched_dynamic /= 2) error stop 4
        end block
        block
            use, non_intrinsic :: omp_lib, only: user_omp_val
            if (user_omp_val /= 77) error stop 5
        end block
    end subroutine test_block_scopes
end program modules_use_nature_02
