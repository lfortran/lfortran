! DATA for several components of nested structures and of extended types.
program data_component_04
implicit none
type :: inner
    integer :: a
    real :: b(3)
end type
type, extends(inner) :: extended
    integer :: n
end type
type :: outer
    type(inner) :: part
    type(inner) :: parts(3)
end type
integer :: i
do i = 1, 3
    call nested(i)
    call inherited(i)
end do

contains

subroutine nested(ncall)
    integer, intent(in) :: ncall
    type(outer) :: v
    integer :: l
    data v%part%a /7/, v%part%b /3*2.5/, v%parts(2)%b(1) /4.5/
    data v%parts(2:3)%a /5, 6/, v%parts(2)%b(2:3) /5.5, 6.5/
    data (v%parts(l)%b(4 - l), l = 1, 1) /8.5/
    if (v%part%a /= 6 + ncall .or. any(v%part%b /= 2.5)) error stop
    if (v%parts(2)%a /= 5 .or. v%parts(3)%a /= 6) error stop
    if (any(v%parts(2)%b /= [4.5, 5.5, 6.5])) error stop
    if (v%parts(1)%b(3) /= 7.5 + ncall) error stop
    v%part%a = v%part%a + 1
    v%parts(1)%b(3) = v%parts(1)%b(3) + 1
end subroutine

subroutine inherited(ncall)
    integer, intent(in) :: ncall
    type(extended) :: v, a(2)
    data v%a /3/, v%n /4/, v%b(2) /1.5/, v%inner%b(1) /2.5/
    data a(2)%a /9/, a%n /1, 2/
    if (v%a /= 2 + ncall .or. v%n /= 4 .or. any(v%b(1:2) /= [2.5, 1.5])) error stop
    if (a(2)%a /= 8 + ncall .or. a(1)%n /= 1 .or. a(2)%n /= 2) error stop
    v%a = v%a + 1
    a(2)%a = a(2)%a + 1
end subroutine
end program
