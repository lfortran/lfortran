! The -E output keeps the lines of the source when a macro uses an argument
! continued with `&` more than once: the surplus continuation lines at the
! end of the expansion are joined, the lines before them keep their
! continuations, so that the expansion has as many newlines as the invocation
#define TWICE(a) a + a
#define THRICE(a) a + a + a
#define F(a, b) a + b + a + b
#define G(a, b) b - a
#define CAT(s) s // s
#define ONE 1
program cpp_preprocess_only_lines4
implicit none
integer :: i, j, k, m
character(len=8) :: c
character(len=12) :: d
#ifndef __GFORTRAN__
! GFortran's traditional-mode preprocessor joins these lines into `1 + & 2`
i = TWICE(1 + &
   2)
j = THRICE(1 + &
   2)
k = TWICE(1 + & ! a comment
   & 2)
i = i + F(1 + &
   2, 3 + &
   4)
j = j + TWICE(1 + &
   2) + TWICE(3 + &
   4)
k = k + TWICE(1 + &
! a comment line
   2)
c = CAT('ab&
   &cd')
d = CAT('a!& b&
   &c')
i = i + TWICE(TWICE(1 + &
   2))
j = j + THRICE(ONE + &
   2 + &
   ONE) + ONE
k = k + G(TWICE(1 + &
   2), 30); i = i + TWICE(3 + &
   4)
! An `!$` line is kept, as it is code with OpenMP, so the lines before it
! are not joined and this expansion adds lines
m = TWICE(1 + &
!$   10 + &
   2)
! A directive line is kept on its own line and not joined, so these
! expansions add lines
m = m + TWICE(1 + &
#pragma foo &
   2)
m = m + TWICE(1 + &
#pragma foo
   2)
#else
i = 52
j = 42
k = 46
c = 'abcdabcd'
d = 'a!& bca!& bc'
m = 18
#endif
if (i /= 52) error stop
if (j /= 42) error stop
if (k /= 46) error stop
if (c /= 'abcdabcd') error stop
if (d /= 'a!& bca!& bc') error stop
if (m /= 18) error stop
if (__LINE__ /= 72) error stop
print *, i, j, k, c, d
end program
