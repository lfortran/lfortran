! Without `--cpp` a directive line between continuation lines is skipped by
! the prescanner, which reports it as ignored and suggests `--cpp`.
program cpp_err113
integer :: x
x = 1 + &
#define Y 1
  & 2
print *, x
end program
