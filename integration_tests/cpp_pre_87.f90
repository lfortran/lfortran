#define X 3
program cpp_pre_87
! The file starts with a UTF-8 byte order mark directly followed by a
! preprocessing directive, which is still processed
implicit none
if (X /= 3) error stop 1
if (__LINE__ /= 7) error stop 2
print *, X
end program
