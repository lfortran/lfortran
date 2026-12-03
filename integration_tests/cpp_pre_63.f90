program cpp_pre_63
! An argument list that starts in a macro replacement is completed by the
! source text after the invocation (C11 6.10.3.4p1)
implicit none
integer :: i, tw_open
tw_open = 10
#define neg(a) (-(a))
#define neg_open neg(
#define neg_open2 neg_open
#define add(a,b) ((a)+(b))
#define add_open add(1,
#define add_open0 add(
#define nest_open add((1
#define add_part add(1+
#define add_more add_part 2
#define twice(a) (2*(a))
#define tw_open twice(tw_open
i = neg_open 5)
if (i /= -5) error stop 1
i = neg_open2 7)
if (i /= -7) error stop 2
i = add_open 2)
if (i /= 3) error stop 3
i = add_open0 4, 5)
if (i /= 9) error stop 4
i = nest_open)*2, 3)
if (i /= 5) error stop 5
i = add_more, 3)
if (i /= 6) error stop 6
i = neg_open add(1, 2))
if (i /= -3) error stop 7
#ifndef __GFORTRAN__
! The traditional-mode preprocessor of GFortran differs from ISO C here:
! a macro name from its own replacement is not replaced again
i = tw_open + 1)
if (i /= 22) error stop 8
#endif
print *, "ok"
end program
