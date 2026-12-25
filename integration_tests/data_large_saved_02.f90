! Threads that enter a procedure for the first time at the same time all see
! the values that DATA gives its large (> 1 MB) saved arrays.
module data_large_saved_02_mod
implicit none
integer, parameter :: n = 2000000
contains

    integer function table(i)
        integer, intent(in) :: i
        integer :: a(2*n)
        data a /n*1, n*2/
        table = a(i)
    end function

end module

program data_large_saved_02
use data_large_saved_02_mod
implicit none
integer :: bad, i
bad = 0
!$omp parallel do num_threads(8) schedule(static, 1) reduction(+: bad)
do i = 1, 64
    if (table(2*n + 1 - i) /= 2) bad = bad + 1
end do
!$omp end parallel do
if (bad /= 0) error stop
end program
