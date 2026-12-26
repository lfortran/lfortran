module string_init_null_char_01_mod
use iso_c_binding, only: c_char, c_null_char
implicit none
character(kind=c_char, len=1), bind(c) :: s(10) = c_null_char
character(len=4) :: m(2) = "m"//c_null_char//"n"
character(len=3), parameter :: p(2) = c_null_char//"p"
type :: t
    character(len=4) :: c(2) = "a"//c_null_char//"b"
end type
end module

program string_init_null_char_01
! A scalar constant that initializes an array can include null characters
use string_init_null_char_01_mod
implicit none
character(kind=c_char, len=5) :: label(3) = "unit"//c_null_char
character(len=5) :: longer(2, 2) = "12"//achar(0)//"4"
character(len=3) :: shorter(2) = "a"//achar(0)//"bcd"
character(len=2) :: big(1000) = achar(0)//"z"
character(len=3) :: zero(2) = achar(0)
character(len=4) :: blank(2) = "ab"
type(t) :: x
integer :: i

do i = 1, 10
    if (iachar(s(i)) /= 0) error stop 1
end do
do i = 1, 2
    if (m(i) /= "m"//achar(0)//"n ") error stop 2
    if (p(i) /= achar(0)//"p ") error stop 3
    if (x%c(i) /= "a"//achar(0)//"b ") error stop 4
    if (longer(i, 1) /= "12"//achar(0)//"4 ") error stop 5
    if (longer(1, i) /= "12"//achar(0)//"4 ") error stop 6
    if (shorter(i) /= "a"//achar(0)//"b") error stop 7
    if (zero(i) /= achar(0)//"  ") error stop 8
    if (blank(i) /= "ab  ") error stop 9
end do
do i = 1, 3
    if (iachar(label(i)(5:5)) /= 0 .or. label(i)(1:4) /= "unit") error stop 10
end do
do i = 1, 1000, 333
    if (iachar(big(i)(1:1)) /= 0 .or. big(i)(2:2) /= "z") error stop 11
end do
call local()

contains

subroutine local()
character(len=3) :: v(3) = "q"//achar(0)
integer :: j
do j = 1, 3
    if (iachar(v(j)(1:1)) /= 113) error stop 12
    if (iachar(v(j)(2:2)) /= 0) error stop 13
    if (iachar(v(j)(3:3)) /= 32) error stop 14
end do
end subroutine

end program
