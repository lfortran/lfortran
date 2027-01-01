! F2018 14.2.2: USE module-nature diagnostics for omp_lib.

subroutine test_nonintrinsic_missing()
    use, non_intrinsic :: omp_lib, only: omp_get_max_threads
end subroutine

module omp_lib
    integer, parameter :: my_val = 99
end module

subroutine test_both_natures_same_scope()
    use, intrinsic :: omp_lib, only: omp_get_max_threads
    use, non_intrinsic :: omp_lib, only: my_val
end subroutine

subroutine test_intrinsic_and_unspecified_same_scope()
    use, intrinsic :: omp_lib, only: omp_get_max_threads
    use :: omp_lib, only: my_val
end subroutine

program test_block_conflict
    block
        use, intrinsic :: omp_lib, only: omp_get_max_threads
        use, non_intrinsic :: omp_lib, only: my_val
    end block
    block
        use, intrinsic :: omp_lib, only: omp_get_max_threads
        use :: omp_lib, only: my_val
    end block
end program
