subroutine omp_implicit_ok()
!$omp parallel private(i)
    i = 1
!$omp end parallel
end subroutine

subroutine omp_implicit_none_private()
    implicit none
!$omp parallel private(j)
    j = 1
!$omp end parallel
end subroutine

subroutine omp_implicit_none_flush()
    implicit none
!$omp flush(x)
end subroutine

subroutine omp_nonvar_private()
!$omp parallel private(sub)
!$omp end parallel
contains
    subroutine sub()
    end subroutine
end subroutine

subroutine omp_invalid_clause_var()
!$omp parallel private(123)
!$omp end parallel
end subroutine

subroutine omp_undeclared_array_section()
!$omp target map(to: a(1:4))
!$omp end target
end subroutine
