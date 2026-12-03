program cpp_err18
! An integer constant in #if that starts with 0 is octal, so 8 and 9 are not
! digits, even in an operand that is not evaluated
#if 0 && 09
#endif
end program
