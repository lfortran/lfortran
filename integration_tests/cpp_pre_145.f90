program cpp_pre_145
! A `#pragma` line that the C preprocessor passes through is ignored
! between a continued character literal and its continuation line
implicit none
character(6) :: s
character(9) :: t
integer :: i
s = 'abc&
#pragma foo
&def'
if (s /= 'abcdef') error stop
s = "abc&
#pragma foo "q"
&def"
if (s /= 'abcdef') error stop
t = 'abc&
#pragma foo
#pragma bar baz
&def&
#pragma qux 'x'
&ghi'
if (t /= 'abcdefghi') error stop
i = 1 + &
#pragma foo
    2
if (i /= 3) error stop
print *, s, t, i
end program
