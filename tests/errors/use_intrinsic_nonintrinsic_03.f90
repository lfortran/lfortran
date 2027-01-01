! Blanket USE, NON_INTRINSIC :: omp_lib inside BLOCK must not load runtime
! omp_lib.mod or shadow host dummy procedures during implicit-interface scanning.

subroutine s(omp_get_max_threads)
    block
        use, non_intrinsic :: omp_lib
        call omp_get_max_threads()
    end block
end subroutine
