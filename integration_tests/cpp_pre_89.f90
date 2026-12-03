program cpp_pre_89
! The body of an object-like #define starts right after the macro name
! when the next character cannot continue the name and is not a (
implicit none
integer :: r
character(len=2) :: c
logical :: l
#define P+1
#define M-1
#define T*2
#define S"s"
#define Q'q'
#define CAT//'b'
#define AND.and..false.
#define E=5
#define PL\
+3
#if 1 P != 2
error stop 1
#endif
if (1 P /= 2) error stop 2
if (3 M /= 2) error stop 3
if (3 T /= 6) error stop 4
c = S
if (c /= 's') error stop 5
c = Q
if (c /= 'q') error stop 6
c = 'a' CAT
if (c /= 'ab') error stop 7
l = .true. AND
if (l) error stop 8
r E
if (r /= 5) error stop 9
if (1 PL /= 4) error stop 10
if (__LINE__ /= 35) error stop 11
#if 0
#define G+1
#endif
#ifdef G
error stop 12
#endif
r = r + 1 P + 1 PL
print *, r
if (r /= 11) error stop 13
end program
