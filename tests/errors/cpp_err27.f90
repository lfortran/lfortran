program cpp_err27
! An #elifdef that is evaluated needs a macro name (#19734)
#if 0
#elifdef
#endif
end program
