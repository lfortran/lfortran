#define SET_VAL(x) x = 42
#define ADD_CONST(x, y) x = x + y
#define INC 10
program cpp_pre_182
    implicit none
    integer :: a, b, c
!$  character(len=*), parameter :: s = "hello &
!$& world"
    a = 0
    b = 1
    c = 0
!   Normal comment: SET_VAL(a) should not affect a
!$Id: don't expand SET_VAL(a)
!$  SET_VAL(a)
  !$  ADD_CONST(b, INC) ! INC in inline comment
!$  c = &
!$& INC + 5
    if (a /= 42) error stop 1
    if (b /= 11) error stop 2
    if (c /= 15) error stop 3
!$  if (s /= "hello  world") error stop 4
end program cpp_pre_182
