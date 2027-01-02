! DATA for sections of size zero of array components: they take no value.
module data_component_12_mod
implicit none
integer, parameter :: nz = 0
type :: part
    integer :: y(3)
end type
type :: item
    integer :: y(3), q
    integer :: m(2, 2)
    character(3) :: s(2)
    type(part) :: b(2)
end type
type(item) :: w, c(2)
data w%y(1:nz), w%q /9/, w%m(2:1, 1), w%m(1, 2) /8/, w%b(1)%y(1:nz), w%b(2)%y(3) /7/
data c(1)%y(1:nz), c(1)%q /6/, c(2)%b(2)%y(2:1), c(2)%q /5/
contains

subroutine check_module()
    if (w%q /= 9 .or. w%m(1, 2) /= 8 .or. w%b(2)%y(3) /= 7) error stop 1
    if (c(1)%q /= 6 .or. c(2)%q /= 5) error stop 2
end subroutine

subroutine check_local(call_number)
    integer, intent(in) :: call_number
    type(item) :: v, a(2)
    data v%y(1:nz), v%q /nz*1, 9/, v%y(2:3) /1, 2/, v%y(3:2), v%m(1, 1) /8/
    data v%s(1:0), v%s(2) /'abc'/, v%b(1:0), v%b(1)%y(1:nz), v%b(2)%y(1) /7/
    data a(1)%y(1:nz), a(1)%q /6/, a(2)%b(2)%y(2:1), a(2)%b(2)%y(2) /5/
    if (v%q /= 8 + call_number .or. any(v%y(2:3) /= [1, 2])) error stop 3
    if (v%m(1, 1) /= 8 .or. v%s(2) /= 'abc' .or. v%b(2)%y(1) /= 7) error stop 4
    if (a(1)%q /= 6 .or. a(2)%b(2)%y(2) /= 5) error stop 5
    v%q = v%q + 1
end subroutine
end module

program data_component_12
use data_component_12_mod
implicit none
type(item) :: v, a(2)
data v%y(1:nz), v%q /9/, v%m(2:1, 1), v%m(2, 1) /8/, v%s(1:0), v%s(1) /'xyz'/
data v%b(1)%y(1:nz), v%b(1)%y(2) /7/, a(1)%y(1:nz), a(2)%b(2)%y(2:1), a(2)%q /6/
if (v%q /= 9 .or. v%m(2, 1) /= 8 .or. v%s(1) /= 'xyz') error stop 6
if (v%b(1)%y(2) /= 7 .or. a(2)%q /= 6) error stop 7
call check_module()
call check_local(1)
call check_local(2)
end program
