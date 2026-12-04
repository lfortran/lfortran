! #19795: with -E, a C preprocessor #warning is reported on stderr (not in the
! preprocessed output on stdout) and the exit status is zero
program cpp_preprocess_only_warn1
implicit none
#define ADD(a, b) a + b
print *, ADD(1, 2)
#warning hello
end program
