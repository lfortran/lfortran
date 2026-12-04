program cpp_pre_90
! A function-like macro name at the end of a line is invoked by a `(` that
! starts a following line: within the invocation a newline is ordinary
! white space (C11 6.10.3p10)
implicit none
integer :: i, v
#define f(x) x
#define sq(x) ((x)*(x))
#define add(a,b) ((a)+(b))
#define h f
#define v(x) (x+100)
i = f
(3)
if (i /= 3) error stop 1
if (__LINE__ /= 15) error stop 2
i = sq
(3)
if (i /= 9) error stop 3
if (__LINE__ /= 19) error stop 4
i = sq

    (4) + 1
if (i /= 17) error stop 5
if (__LINE__ /= 24) error stop 6
i = add
  (sq(2), 1)
if (i /= 5) error stop 7
if (__LINE__ /= 28) error stop 8
! An object-like macro replaced by a function-like macro name
i = h
(6)
if (i /= 6) error stop 9
if (__LINE__ /= 33) error stop 10
! Not followed by `(`: the name is not a macro invocation
v = 7
i = v
if (i /= 7) error stop 11
i = v &
  + 1
if (i /= 8) error stop 12
if (__LINE__ /= 41) error stop 13
print *, "ok"
end program
