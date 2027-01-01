program transfer_char_length_01
! TRANSFER of a character to an array without SIZE: the size follows from the
! length of SOURCE. Its declaration can use any integer kind (#22428).
implicit none
integer :: calls = 0
integer(8), target :: k = 5
integer(8), pointer :: p
character :: a(5)

call integer_8_length(k, "hello world")
call integer_1_length(5_1)
p => k
call pointer_length(p)
call check(split("hello", k - 1), "hell")
a = transfer(greeting(k), a)
call check(a, "hello")
if (calls /= 1) error stop 5
print *, "ok"

contains

subroutine check(c, expected)
character, intent(in) :: c(:)
character(*), intent(in) :: expected
integer :: i
if (size(c) /= len(expected)) error stop 1
do i = 1, size(c)
    if (c(i) /= expected(i:i)) error stop 2
end do
end subroutine

subroutine integer_8_length(n, d)
integer(8), intent(in) :: n
character(n), intent(in) :: d
character(n) :: w, v(2)
character :: a(5)
w = "hello"
v = "world"
a = transfer(w, a)
call check(a, "hello")
call check(transfer(d, ["x"]), "hello")
call check(transfer(v(2), ["x"]), "world")
call check(transfer(adjustl(w), ["x"]), "hello")
call check([transfer(w, ["x"]), "!"], "hello!")
if (size(transfer(w, [1])) /= 2) error stop 3
if (size(transfer(w, ["ab"])) /= 3) error stop 4
block
    character :: b(size(transfer(w, a)))
    b = transfer(w, b)
    call check(b, "hello")
end block
end subroutine

subroutine integer_1_length(n)
integer(1), intent(in) :: n
character(n) :: w
w = "hello"
call check(transfer(w, ["x"]), "hello")
end subroutine

subroutine pointer_length(n)
integer(8), pointer, intent(in) :: n
character(n) :: w
w = "hello"
call check(transfer(w, ["x"]), "hello")
end subroutine

! The caller needs the size of the result
function split(text, n) result(r)
integer(8), intent(in) :: n
character(n), intent(in) :: text
character :: r(size(transfer(text, ["x"])))
r = transfer(text, r)
end function

function greeting(n) result(r)
integer(8), intent(in) :: n
character(n) :: r
calls = calls + 1
r = "hello"
end function

end program
