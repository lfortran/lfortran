program cpp_err22
! A string is not valid in an #if expression
#define VERSION "1.0"
#if VERSION == "1.0"
#endif
end program
