! #19795: with -E --no-warnings, a C preprocessor #warning is suppressed and
! only the preprocessed output is printed on stdout
program cpp_preprocess_only_warn2
implicit none
#define ADD(a, b) a + b
print *, ADD(1, 2)
#warning hello
end program
