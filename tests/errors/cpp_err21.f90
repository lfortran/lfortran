program cpp_err21
! An #if expression that is empty after macro replacement is an error
#define EMPTY
#if EMPTY
#endif
end program
