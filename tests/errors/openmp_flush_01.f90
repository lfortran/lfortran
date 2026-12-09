program openmp_flush_01
    implicit none
    integer :: a
    a = 1
    !$omp flush(a) seq_cst
    !$omp flush(a
    !$omp flush()
    !$omp flush(a, )
    !$omp flush(b)
    !$omp flush(sub)
    !$omp flush nowait
contains
    subroutine sub()
    end subroutine
end program
