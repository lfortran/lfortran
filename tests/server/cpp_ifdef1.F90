program p
integer :: x
#ifdef FOO
x = 1
#endif
x = 2
print *, x
end program
