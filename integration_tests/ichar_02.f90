program ichar_02
! ichar of character variables, including a code above 127 and single
! characters of a string in a loop
implicit none
character(len=1) :: c, hi
character(len=5) :: s
integer :: i, total
integer(8) :: k8
c = "A"
if (ichar(c) /= 65) error stop
k8 = ichar(c, kind=8)
if (k8 /= 65_8) error stop
hi = char(200)
if (ichar(hi) /= 200) error stop
s = "Hello"
total = 0
do i = 1, len(s)
    total = total + ichar(s(i:i))
end do
if (total /= 500) error stop
print *, ichar(c), k8, ichar(hi), total
end program
