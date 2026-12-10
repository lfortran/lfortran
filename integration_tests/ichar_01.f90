program ichar_01
! ichar of a dummy argument, of single characters of a named constant
! in a loop, with an explicit kind, and of a literal
implicit none
character(len=*), parameter :: s = "Hello"
integer :: i, total
total = 0
do i = 1, len(s)
    total = total + ichar(s(i:i))
end do
if (total /= 500) error stop
call check("A", 65)
call check8("z", 122_8)
if (ichar("A") /= 65) error stop
print *, total
contains
    subroutine check(c, expected)
    character(len=1), intent(in) :: c
    integer, intent(in) :: expected
    if (ichar(c) /= expected) error stop
    end subroutine
    subroutine check8(c, expected)
    character(len=1), intent(in) :: c
    integer(8), intent(in) :: expected
    integer(8) :: k
    k = ichar(c, kind=8)
    if (k /= expected) error stop
    if (kind(ichar(c, kind=8)) /= 8) error stop
    end subroutine
end program
