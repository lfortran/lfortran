! DATA implied DO loops over structure components, components of several
! structures, substrings and pointers: the variables are initialized once.
module data_component_03_mod
implicit none
type :: inner
    integer :: a
    real :: b(2)
end type
type :: item
    integer :: k
    integer :: m(2, 3)
    character(4) :: s
    type(inner) :: parts(3)
end type
type :: node
    integer :: k
    integer, pointer :: p
end type
integer :: j
integer, target, save :: one = 1, two = 2
type(item) :: g, ga(2)
type(node) :: gn(2)
data (g%m(2, j), j = 1, 3) /1, 2, 3/, (ga(j)%k, ga(j)%parts(j)%a, j = 1, 2) /4, 5, 6, 7/
data g%parts%a /3*8/, ga(2)%s(2:3) /"xy"/
data gn(1)%p /null()/, gn(1)%k /3/
contains

subroutine components(ncall)
    integer, intent(in) :: ncall
    type(item) :: v, a(3), other
    integer :: i, l
    save :: other
    data ((v%m(i, l), i = 1, 2), l = 1, 3) /1, 2, 3, 4, 5, 6/
    data (v%parts(i)%a, (v%parts(i)%b(l), l = 1, 2), i = 1, 3) &
        /1, 1.5, 2.5, 2, 3.5, 4.5, 3, 5.5, 6.5/
    data v%s(2:3) /"bc"/, v%s(1:1) /"a"/
    data a%k /1, 2, 3/, a(2:3)%s /2*"wxyz"/, (a(i)%m(1, i), i = 1, 3) /3*7/
    data a(2)%parts(1:2)%a /4, 5/
    if (any(v%m /= reshape([ncall, 2, 3, 4, 5, 6], [2, 3]))) error stop
    do i = 1, 3
        if (v%parts(i)%a /= i) error stop
        if (any(v%parts(i)%b /= [2 * i - 0.5, 2 * i + 0.5])) error stop
        if (a(i)%m(1, i) /= 7 .or. a(i)%k /= i * ncall) error stop
    end do
    if (v%s(1:3) /= "abc") error stop
    if (a(2)%s /= "wxyz" .or. a(3)%s /= "wxyz") error stop
    if (a(2)%parts(1)%a /= 4 .or. a(2)%parts(2)%a /= 5) error stop
    if (any(other%m /= 0) .or. other%k /= 0 .or. other%parts(3)%a /= 0) error stop
    v%m(1, 1) = v%m(1, 1) + 1
    do i = 1, 3
        a(i)%k = a(i)%k + i
    end do
end subroutine

subroutine pointers(ncall)
    integer, intent(in) :: ncall
    type(node) :: v, t, a(2)
    data v%p /null()/, v%k /4/, t%p /one/, a(1)%p, a(2)%p /2*null()/
    if (v%k /= 3 + ncall) error stop
    if (associated(v%p) .neqv. ncall > 1) error stop
    if (t%p /= min(ncall, 2)) error stop
    if (associated(a(1)%p) .or. (associated(a(2)%p) .neqv. ncall > 1)) error stop
    v%k = v%k + 1
    v%p => one
    t%p => two
    a(2)%p => two
end subroutine
end module

block data
type :: pair
    sequence
    integer :: k, m(3)
end type
type(pair) :: c, d(2)
integer :: i
common /data_component_03_block/ c, d
data c%k /1/, (c%m(i), i = 1, 3) /2, 3, 4/, (d(i)%m(i), i = 1, 2) /5, 6/
end block data

program data_component_03
use data_component_03_mod
implicit none
type :: pair
    sequence
    integer :: k, m(3)
end type
type(pair) :: c, d(2)
type(inner) :: w(2)
integer :: i
common /data_component_03_block/ c, d
data (w(i)%b(i), w(i)%a, i = 1, 2) /1.5, 1, 2.5, 2/

if (any(g%m(2, :) /= [1, 2, 3])) error stop
if (g%parts(1)%a /= 8 .or. g%parts(3)%a /= 8) error stop
if (ga(1)%k /= 4 .or. ga(1)%parts(1)%a /= 5) error stop
if (ga(2)%k /= 6 .or. ga(2)%parts(2)%a /= 7 .or. ga(2)%s(2:3) /= "xy") error stop
if (associated(gn(1)%p) .or. gn(1)%k /= 3) error stop
if (w(1)%b(1) /= 1.5 .or. w(1)%a /= 1) error stop
if (w(2)%b(2) /= 2.5 .or. w(2)%a /= 2) error stop
if (c%k /= 1 .or. any(c%m /= [2, 3, 4])) error stop
if (d(1)%m(1) /= 5 .or. d(2)%m(2) /= 6) error stop
do i = 1, 3
    call components(i)
    call pointers(i)
end do
end program
