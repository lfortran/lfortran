! A DATA statement of a procedure gives variables in COMMON blocks their
! initial values once, before the program starts, and not at each call
! (#22145). The standard allows this only in BLOCK DATA; it is a common
! extension.
module data_common_01_m
implicit none
contains
    subroutine in_module(call_number)
        integer, intent(in) :: call_number
        integer :: n
        common /module_block/ n
        data n /40/
        n = n + 1
        if (n /= 40 + call_number) error stop 1
    end subroutine
end module

program data_common_01
use data_common_01_m, only: in_module
implicit none
interface
    subroutine whole(call_number)
        integer, intent(in) :: call_number
    end subroutine
    subroutine parts(call_number)
        integer, intent(in) :: call_number
    end subroutine
    subroutine characters(call_number)
        integer, intent(in) :: call_number
    end subroutine
    subroutine aliases(call_number)
        integer, intent(in) :: call_number
    end subroutine
    subroutine pointers(call_number)
        integer, intent(in) :: call_number
    end subroutine
    subroutine blank(call_number)
        integer, intent(in) :: call_number
    end subroutine
end interface
integer :: i, view(3)
common /whole_block/ view
! The values are there before the first call
if (any(view /= [0, 5, 5])) error stop 2
do i = 1, 3
    call whole(i)
    call parts(i)
    call characters(i)
    call aliases(i)
    call pointers(i)
    call blank(i)
    call in_module(i)
    call internal(i)
end do
if (any(view /= [3, 8, 5])) error stop 3
contains
    subroutine internal(call_number)
        integer, intent(in) :: call_number
        integer :: n
        common /internal_block/ n
        data n /70/
        n = n + 1
        if (n /= 70 + call_number) error stop 4
    end subroutine
end program

subroutine whole(call_number)
implicit none
integer, intent(in) :: call_number
integer :: n, a(2)
common /whole_block/ n, a
data n /0/, a /2*5/
n = n + 1
a(1) = a(1) + 1
if (n /= call_number) error stop 5
if (a(1) /= 5 + call_number .or. a(2) /= 5) error stop 6
end subroutine

subroutine parts(call_number)
implicit none
integer, intent(in) :: call_number
integer :: i, j
real(8) :: elements(3)
integer :: section(4), loop(2, 2)
complex :: z
logical :: first
common /parts_block/ elements, section, loop, z, first
data elements(1) /1.5d0/, elements(3) /3.5d0/
data section(2:3) /2*7/
data ((loop(i, j), i = 1, 2), j = 1, 2) /1, 2, 3, 4/
data z /(1.0, 2.0)/, first /.true./
if (first .neqv. call_number == 1) error stop 7
first = .false.
elements = elements + 1
section = section + 1
loop(1, 2) = loop(1, 2) + 1
z = z + 1
if (abs(elements(1) - (1.5d0 + call_number)) > 1d-12) error stop 8
if (abs(elements(3) - (3.5d0 + call_number)) > 1d-12) error stop 9
if (any(section(2:3) /= 7 + call_number)) error stop 10
if (loop(1, 1) /= 1 .or. loop(2, 1) /= 2) error stop 11
if (loop(1, 2) /= 3 + call_number .or. loop(2, 2) /= 4) error stop 12
if (abs(z - cmplx(1 + call_number, 2)) > 1e-5) error stop 13
end subroutine

subroutine characters(call_number)
implicit none
integer, intent(in) :: call_number
character(4) :: name, list(2)
character(6) :: pieces
common /character_block/ name, list, pieces
data name /'ab'/, list /2*'cd'/
data pieces(1:3) /'uvw'/, pieces(4:6) /'xyz'/
if (call_number == 1) then
    if (name /= 'ab' .or. any(list /= 'cd')) error stop 14
    if (pieces /= 'uvwxyz') error stop 15
else
    if (name /= 'new' .or. list(1) /= 'cd') error stop 16
    if (list(2) /= 'last' .or. pieces /= 'u--xyz') error stop 17
end if
name = 'new'
list(2) = 'last'
pieces(2:3) = '--'
end subroutine

subroutine aliases(call_number)
implicit none
integer, intent(in) :: call_number
integer :: n, a(3), all_of_it(4), pair(2), m
common /alias_block/ n, a
common /pair_block/ m
equivalence (n, all_of_it), (m, pair)
data all_of_it /1, 2, 3, 4/
data pair(1) /8/, pair(2) /9/
n = n + 1
a(3) = a(3) + 1
pair = pair + 1
if (any(all_of_it /= [1 + call_number, 2, 3, 4 + call_number])) error stop 18
if (m /= 8 + call_number .or. pair(2) /= 9 + call_number) error stop 19
end subroutine

subroutine pointers(call_number)
implicit none
integer, intent(in) :: call_number
integer, pointer :: p
integer, target, save :: t = 6
common /pointer_block/ p
data p /null()/
if (associated(p) .neqv. call_number > 1) error stop 20
p => t
end subroutine

subroutine blank(call_number)
implicit none
integer, intent(in) :: call_number
integer :: n
common n
data n /30/
n = n + 1
if (n /= 30 + call_number) error stop 21
end subroutine
