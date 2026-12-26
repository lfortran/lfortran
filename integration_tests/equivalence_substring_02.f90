! Substrings of character(kind=4) in EQUIVALENCE. This is not run with
! GFortran 16, which counts the characters before the substring as bytes.
subroutine partial()
implicit none
integer :: i
character(6, 4) :: s
character(4, 4) :: x, left, right(2)
character(8, 4) :: kept
character(2, 4) :: part
integer :: n = 0
save kept, n
equivalence (s(3:6), x), (left(3:4), right(1)(1:2)), (kept(5:6), part)
s = 4_'abcdef'
if (any([(ichar(x(i:i)), i = 1, 4)] /= [(ichar('b') + i, i = 1, 4)])) error stop
x = 4_'WXYZ'
if (ichar(s(2:2)) /= ichar('b') .or. ichar(s(3:3)) /= ichar('W')) error stop
if (ichar(s(6:6)) /= ichar('Z')) error stop
right = 4_'....'
left = 4_'pqrs'
if (ichar(right(1)(1:1)) /= ichar('r') .or. ichar(right(1)(2:2)) /= ichar('s')) error stop
if (ichar(right(1)(3:3)) /= ichar('.')) error stop
right(1)(2:2) = 4_'S'
if (ichar(left(4:4)) /= ichar('S') .or. ichar(left(2:2)) /= ichar('q')) error stop
n = n + 1
if (n == 1) then
    kept = 4_'abcdefgh'
    if (ichar(part(2:2)) /= ichar('f')) error stop
    part = 4_'EF'
else
    if (ichar(part(1:1)) /= ichar('E') .or. ichar(kept(6:6)) /= ichar('F')) error stop
    if (ichar(kept(4:4)) /= ichar('d') .or. ichar(kept(7:7)) /= ichar('g')) error stop
end if
end subroutine

program equivalence_substring_02
implicit none
call partial()
call partial()
end program
