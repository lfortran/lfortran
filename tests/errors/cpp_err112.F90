! A directive line produced by macro expansion between continuation lines is
! skipped by the prescanner: the warning must not suggest `--cpp`.
#define D #define Y 1
program cpp_err112
integer :: x
x = 1 + &
D
  & 2
print *, x
end program
