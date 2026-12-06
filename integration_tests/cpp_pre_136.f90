program cpp_pre_136
! A macro that uses an argument continued with `&` more than once: the
! surplus continuation lines of the expansion are joined, which keeps the
! values and the line numbers after the invocation
implicit none
integer :: i, j
character(len=8) :: c
character(len=12) :: d
#define TWICE(a) a + a
#define THRICE(a) a + a + a
#define F(a, b) a + b + a + b
#define CAT(s) s // s
#define G(a, b) b - a
#define ONE 1
#ifndef __GFORTRAN__
! GFortran's traditional-mode preprocessor joins these lines into `1 + & 2`
i = TWICE(1 + &
   2)
if (i /= 6) error stop 1
if (__LINE__ /= 20) error stop 2
i = THRICE(1 + &
   2)
if (i /= 9) error stop 3
i = TWICE(1 + & ! a comment
   & 2)
if (i /= 6) error stop 4
if (__LINE__ /= 27) error stop 5
i = F(1 + &
   2, 3 + &
   4)
if (i /= 20) error stop 6
i = TWICE(1 + &
   2) + TWICE(3 + &
   4)
if (i /= 20) error stop 7
if (__LINE__ /= 36) error stop 8
j = TWICE(i + &
! a comment line
   2)
if (j /= 44) error stop 9
c = CAT('ab&
   &cd')
if (c /= 'abcdabcd') error stop 10
i = TWICE(TWICE(1 + &
   2))
if (i /= 12) error stop 11
if (__LINE__ /= 47) error stop 12
d = CAT('a!& b&
   &c')
if (d /= 'a!& bca!& bc') error stop 13
i = TWICE(1 + &
   2); j = TWICE(3 + &
   4)
if (i /= 6 .or. j /= 14) error stop 14
i = THRICE(ONE + &
   2 + &
   ONE) + ONE
if (i /= 13) error stop 15
i = G(TWICE(1 + &
   2), 30)
if (i /= 34) error stop 16
if (__LINE__ /= 62) error stop 17
! Without a leading `&` the continuation starts at the first column
i = TWICE(12&
34)
if (i /= 2468) error stop 18
if (__LINE__ /= 67) error stop 19
! A directive line in the argument stays on its own line
i = TWICE(1 + &
#pragma foo &
   2)
if (i /= 6) error stop 20
if (__LINE__ /= 73) error stop 21
#endif
print *, "ok"
end program
