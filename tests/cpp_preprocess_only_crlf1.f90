! --cpp -E: a #define body in a file with CRLF line endings does not keep
! the carriage return (this file must keep its CRLF line endings)
#define ONE 1
#define TWICE(a) a + a
#define C2 2 /* c */
#define SPLIT 3 + \
  4
program cpp_preprocess_only_crlf1
integer :: i
i = TWICE(1 + 2) + ONE + C2 + SPLIT + 0
print *, i
end program
