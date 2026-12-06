program cpp_pre_140
! A comment line between the continuation lines of a character literal does
! not close the literal, even if it contains the literal's quote
implicit none
#define FOO 7
#define BAR 8
character(*), parameter :: s1 = "a&
! a comment with "quote
&c&
&d"
character(*), parameter :: s2 = "a&
! a comment with "quote
c&
d"
character(*), parameter :: s3 = "a&
   ! an indented comment with "quote
&c&
&d"
character(*), parameter :: s4 = 'a&
! a comment with 'quote
&c&
&d'
character(*), parameter :: s5 = "a&
#define BAZ 9
! a comment after a directive with "quote
&c&
&d"
integer :: i, j, k
i = FOO
j = BAR
k = BAZ
if (s1 /= "acd") error stop
if (s2 /= "acd") error stop
if (s3 /= 'acd') error stop
if (s4 /= 'acd') error stop
if (s5 /= "acd") error stop
if (i /= 7) error stop
if (j /= 8) error stop
if (k /= 9) error stop
print *, s1, s2, s3, s4, s5, i, j, k
end program
