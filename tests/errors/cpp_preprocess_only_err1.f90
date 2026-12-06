! #19652: with -E, a C preprocessor error is reported on stderr (not in the
! preprocessed output on stdout) and the exit status is nonzero
program cpp_preprocess_only_err1
implicit none
#define ADD(a, b) a + b
print *, ADD(1, 2)
#error boom
end program
