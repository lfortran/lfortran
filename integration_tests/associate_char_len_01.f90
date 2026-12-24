! An associate name for a character array dummy argument of assumed length has
! its own string descriptor, also next to another pointer.
module associate_char_len_01_mod
implicit none
contains

subroutine check(words, other)
character(len=*), intent(inout) :: words(:)
character(len=:), pointer :: other(:)
integer :: i
associate (w => words)
    if (len(w) /= 6) error stop 1
    if (size(w) /= 3) error stop 2
    if (w(2) /= "second") error stop 3
    do i = 1, 3
        w(i)(1:1) = "*"
    end do
end associate
if (associated(other)) error stop 4
end subroutine
end module

program associate_char_len_01
use associate_char_len_01_mod
implicit none
character(len=6) :: a(3) = ["first ", "second", "third "]
character(len=:), pointer :: p(:)
nullify(p)
call check(a, p)
if (any(a /= ["*irst ", "*econd", "*hird "])) error stop 5
print *, "ok"
end program
