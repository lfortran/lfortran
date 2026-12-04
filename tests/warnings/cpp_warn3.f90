program cpp_warn3
! A directive name ends where an identifier ends: outside a skipped group
! #iffy, #warnings, #errorx and #elif1 are unknown directives, which are
! ignored with a warning (#19732)
implicit none
integer :: x
x = 5
#iffy
#warnings x
#errorx y
#if 1
#elif1
#endif
print *, x
end program
