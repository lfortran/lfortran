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
        use, non_intrinsic :: omp_lib, only: my_omp_const, my_omp_var, my_extra
        if (my_omp_const /= 7) error stop 2
        if (my_omp_var /= 42) error stop 3
        if (my_extra() /= 42) error stop 4
    end subroutine test_nonintrinsic_omp

    subroutine test_unspecified_omp()
        use :: omp_lib, only: my_omp_const
        if (my_omp_const /= 7) error stop 5
    end subroutine test_unspecified_omp

    subroutine test_block_scopes()
        block
            use, intrinsic :: omp_lib, only: omp_sched_dynamic
            if (omp_sched_dynamic /= 2) error stop 6
        end block
        block
            use, non_intrinsic :: omp_lib, only: my_omp_const
            if (my_omp_const /= 7) error stop 7
        end block
    end subroutine test_block_scopes
end program modules_use_nature_02
