! DATA for a component of an array of structures where the component is an
! array of rank two. The initial value of the component must keep its rank.
module data_component_01_mod
implicit none
type :: inner
    integer :: m(2, 2)
    character(2) :: c(2, 2)
end type
type :: outer
    type(inner) :: x(2, 2)
end type
type(inner) :: g(2)
data g(1)%m(2, 1) /5/, g(2)%m /1, 2, 3, 4/
end module

program data_component_01
use data_component_01_mod
implicit none
type(inner) :: a(2)
type(outer) :: b(2)
data a(2)%m(2, 1) /5/, a(1)%m(:, 2) /6, 7/, a(1)%c(2, 2) /"q"/
data a(2)%c /4*"ab"/
data b(2)%x(1, 2)%m(2, 2) /8/

if (any(g(1)%m /= reshape([0, 5, 0, 0], [2, 2]))) error stop
if (any(g(2)%m /= reshape([1, 2, 3, 4], [2, 2]))) error stop
if (any(a(1)%m(:, 2) /= [6, 7])) error stop
if (a(2)%m(2, 1) /= 5) error stop
if (a(1)%c(2, 2) /= "q ") error stop
if (any(a(2)%c /= "ab")) error stop
if (b(2)%x(1, 2)%m(2, 2) /= 8) error stop
end program
