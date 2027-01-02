! DATA for components of a scalar structure gives the variable, not its type,
! an initial value. The variable has the SAVE attribute and is initialized
! once, not at every call (#16995), and other objects of the type do not get
! the values (#15134).
module data_component_02_mod
implicit none
type :: inner
    integer :: a
    real :: b(3)
end type
type :: item
    integer :: k
    integer :: m(2, 2)
    real(8) :: x(4)
    complex :: z
    logical :: l
    character(3) :: s
    character(2) :: names(2)
    type(inner) :: part
    type(inner) :: parts(2)
end type
type(item) :: g, h
data g%k /3/, g%parts(2)%a /6/
data g%m(:, 2) /4, 5/
contains

subroutine check_module()
    if (g%k /= 3 .or. any(g%m(:, 2) /= [4, 5])) error stop
    if (g%parts(2)%a /= 6) error stop
    if (h%k /= 0 .or. any(h%m /= 0) .or. h%parts(2)%a /= 0) error stop
end subroutine

subroutine local(ncall)
    integer, intent(in) :: ncall
    type(item) :: v
    data v%k /3/, v%m /1, 2, 3, 4/, v%x(2:3) /2*0.5d0/
    data v%z /(1.0, -2.0)/, v%l /.true./, v%s /"ab"/, v%names /"cd", "e"/
    data v%part%a /7/, v%parts(2)%a /4/
    data v%x(1) /8d0/
    if (v%k /= 2 + ncall) error stop
    if (v%m(1, 1) /= ncall .or. v%m(2, 2) /= 4) error stop
    if (any(v%x(1:3) /= [8d0, 0.5d0, 0.5d0 * ncall])) error stop
    if (v%z /= ncall * (1.0, -2.0)) error stop
    if (v%l .neqv. ncall == 1) error stop
    if (v%s /= "ab" .or. any(v%names /= ["cd", "e "])) error stop
    if (v%part%a /= 6 + ncall) error stop
    if (v%parts(2)%a /= 4 * ncall) error stop
    v%k = v%k + 1
    v%m(1, 1) = v%m(1, 1) + 1
    v%x(3) = v%x(3) + 0.5d0
    v%z = v%z + (1.0, -2.0)
    v%l = .false.
    v%part%a = v%part%a + 1
    v%parts(2)%a = v%parts(2)%a + 4
end subroutine

recursive subroutine recurse(depth)
    integer, intent(in) :: depth
    type(inner) :: v
    data v%a /10/, v%b(2) /20.0/
    if (v%a /= 13 - depth .or. v%b(2) /= 20) error stop
    v%a = v%a + 1
    if (depth > 1) call recurse(depth - 1)
    if (v%a /= 13) error stop
end subroutine

integer function other()
    type(item), save :: w
    other = w%k + sum(w%m) + w%part%a + w%parts(2)%a
    if (w%l .or. any(w%x /= 0)) other = -1
end function
end module

program data_component_02
use data_component_02_mod
implicit none
type(item) :: v
integer :: i
data v%k /9/, v%part%a /8/

if (v%k /= 9 .or. v%part%a /= 8) error stop
call check_module()
do i = 1, 3
    call local(i)
end do
call recurse(3)
if (other() /= 0) error stop
do i = 1, 3
    call internal(i)
    block
        type(inner) :: w
        data w%a /5/
        if (w%a /= 4 + i) error stop
        w%a = w%a + 1
    end block
end do

contains

subroutine internal(ncall)
    integer, intent(in) :: ncall
    type :: pair
        integer :: first, second
    end type
    type(pair) :: p
    data p%second /2/, p%first /1/
    if (p%first /= ncall .or. p%second /= 2) error stop
    p%first = p%first + 1
end subroutine
end program
