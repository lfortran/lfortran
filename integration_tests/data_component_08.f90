! DATA for one component of a threadprivate module variable whose type has the
! default target of a pointer: each thread has a copy with the initial values.
module data_component_08_mod
implicit none
integer, target, save :: number = 77
type :: item
    integer :: k
    integer, pointer :: p => number
    integer :: last = 9
end type
type(item), save :: v
!$omp threadprivate(v)
data v%k /3/
end module

program data_component_08
use data_component_08_mod
implicit none
integer :: bad
bad = 0
!$omp parallel num_threads(4) reduction(+:bad)
if (v%k /= 3 .or. v%p /= 77 .or. v%last /= 9) bad = bad + 1
!$omp end parallel
if (bad /= 0) error stop
end program
