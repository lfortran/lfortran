program transfer_scalar_mold_01
! With a scalar MOLD and without SIZE the result of TRANSFER is a scalar. An
! assignment to an array gives this one value to every element (#22427).
implicit none
type :: t
    character :: c(5)
end type
character(5) :: s = "world"
character :: one = "w", a(5), b(2, 2)
character(2) :: two(3)
character, allocatable :: d(:)
integer :: i(3), code
type(t) :: x

a = transfer(s, "x")
if (any(a /= "w")) error stop 1
a = transfer("world", "x")
if (any(a /= "w")) error stop 2
b = transfer(s, "x")
if (any(b /= "w")) error stop 3
two = transfer(s, "xy")
if (any(two /= "wo")) error stop 4
x%c = transfer(s, "x")
if (any(x%c /= "w")) error stop 5

! A source that is shorter than the array, and an expression
a = transfer(one, "x")
if (any(a /= "w")) error stop 6
a = transfer(s(2:) // "!", "x")
if (any(a /= "o")) error stop 7

! Only the elements of a section change
a = "-"
a(1:5:2) = transfer(s, "x")
if (any(a /= ["w", "-", "w", "-", "w"])) error stop 8
allocate(d(5))
d = transfer(s, "x")
if (size(d) /= 5 .or. any(d /= "w")) error stop 15
d = "-"
d(5:1:-2) = transfer(s, "x")
if (any(d /= ["w", "-", "w", "-", "w"])) error stop 9
d = "-"
call fill_characters(d(2:4:2), s)
if (any(d /= ["-", "w", "-", "w", "-"])) error stop 10

! An array of another type
code = transfer(s, code)
i = transfer(s, 1)
if (any(i /= code)) error stop 11
i = 0
call fill_integers(i(:2), s)
if (any(i /= [code, code, 0])) error stop 12

! SIZE or an array MOLD gives an array: each element gets its own character
a = transfer(s, "x", 5)
if (any(a /= ["w", "o", "r", "l", "d"])) error stop 13
a = transfer(s, a)
if (any(a /= ["w", "o", "r", "l", "d"])) error stop 14
print *, "ok"

contains

subroutine fill_characters(c, source)
character, intent(out) :: c(:)
character(*), intent(in) :: source
c = transfer(source, "x")
end subroutine

subroutine fill_integers(k, source)
integer, intent(out) :: k(:)
character(*), intent(in) :: source
k = transfer(source, 1)
end subroutine

end program
