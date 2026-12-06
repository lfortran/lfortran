! Locations of errors after preprocessor constructs that span lines
#define ADD(a, b) ((a) + (b))
#define TWICE(a) \
    (2 * (a))
program cpp9
#ifdef NOT_DEFINED
this line is skipped
#else
implicit none
#endif
integer :: i, j
i = 1 + /* a comment
   over two lines */ undeclared_a
j = ADD(i,
   2) + undeclared_b
i = ADD(i, &
   j) + undeclared_c
j = ADD(i, /* a comment in
   an argument */ 3) + undeclared_d
i = TWICE(
   j)
#if 0
skipped
#endif
j = undeclared_e + i
end program
