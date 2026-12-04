! The -E output keeps the lines of the source: a directive line, each
! continuation line of a directive and each line of a skipped group
! become a blank line
#define N 7
#define SUM(a, b) \
    ((a) + \
     (b))
#ifdef N
program cpp_preprocess_only_lines1
#endif
#if 0
this line is skipped
#ifdef N
so is this one
#endif
#else
implicit none
#endif
integer :: i
i = SUM(N, 3)
#undef N
#
if (i /= 10) error stop
print *, i
end program
