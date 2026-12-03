program preprocessor25
! A macro is not replaced again while its own replacement is rescanned
! (C11 6.10.3.4p2): a self-referential macro in #if is left as an
! identifier, which evaluates to 0
implicit none
#define A A
#define B C
#define C B
#define H H + 1
#define G(x) x + 1
#define S(x) x
#define T S(T)
#if A
print *, "A"
#else
print *, 1
#endif
#if B || C
print *, "B || C"
#else
print *, 2
#endif
#if defined(A) && A == 0
print *, 3
#endif
#if H == 1 && G(H) == 2
print *, 4
#endif
#if T == 0
print *, 5
#endif
end program
