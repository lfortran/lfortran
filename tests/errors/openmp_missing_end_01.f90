subroutine s(a)
implicit none
integer, intent(inout) :: a
!$omp parallel
a = a + 1
end subroutine

program openmp_missing_end_01
implicit none
integer :: a
a = 1
call s(a)
print *, a
end program

subroutine s2(x, y)
implicit none
integer, intent(out) :: x, y
!$omp parallel sections
!$omp section
x = 1
!$omp section
y = 2
end subroutine
