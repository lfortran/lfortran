! DATA for components of a structure in the C and Fortran backends.
program data_component_05
implicit none
type :: inner
    real(8) :: y
end type
type :: item
    integer :: k
    integer :: m(2, 3)
    integer :: n(0:2)
    real(8) :: x(2)
    type(inner) :: p
end type
type(item) :: v
integer :: i
data v%k /3/, v%m /1, 2, 3, 4, 5, 6/, v%n /7, 8, 9/, v%x /2*0.5d0/
data v%p%y /2.5d0/

if (v%k /= 3 .or. v%m(2, 1) /= 2 .or. v%m(1, 3) /= 5) error stop
if (v%n(0) /= 7 .or. v%n(2) /= 9) error stop
if (abs(v%x(1) + v%x(2) - 1d0) > 1d-12) error stop
if (abs(v%p%y - 2.5d0) > 1d-12) error stop
do i = 1, 3
    call check(i)
end do
contains

subroutine check(call_number)
    integer, intent(in) :: call_number
    type(item) :: w
    data w%k /7/, w%m /6*8/, w%n /3*9/, w%x /2*0d0/, w%p%y /1.5d0/
    if (w%k /= 7 * call_number .or. w%n(2) /= 8 + call_number) error stop
    w%k = w%k + 7
    w%n(2) = w%n(2) + 1
end subroutine
end program
