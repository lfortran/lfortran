! The -E output keeps the lines of the source: the newlines of a C comment
! or a macro invocation that spans lines become blank lines after the
! output line, which is not split. The newlines that the expansion keeps,
! after a `&` continuation or a `!` comment, are not added again. Inside a
! continued character literal or expansion, they follow its first newline
#define ADD(a, b) ((a) + (b))
program cpp_preprocess_only_lines2
/* a C comment
   over two lines */
implicit none
integer :: i, j
character(len=10) :: s
i = 1 + /* a comment in
   a statement */ 2
j = i /* a comment
   over three
   lines */ + 3
  /* a comment
  */ j = j + 1
i = ADD(i, /* a comment in
   an argument */ j)
j = ADD(i,
   1)
#ifndef __GFORTRAN__
! GFortran's traditional-mode preprocessor joins these lines into `( & 0)`
i = ADD(i, &
   0)
j = ADD(j, & ! a comment
   0)
i = i + /* a comment
   */ ADD(1, &
   -1)
#endif
s = 'ab' // /* a comment
   */ 'cd&
   &ef'
if (i /= 10) error stop
if (j /= 11) error stop
if (s /= 'abcdef') error stop
print *, i, j, s
end program
