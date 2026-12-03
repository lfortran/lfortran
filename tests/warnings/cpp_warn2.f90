program cpp_warn2
! A /* */ comment continues a #warning line; the comment is not part of the
! message (#19706)
implicit none
integer :: x
#warning first /* multi
 line */ second
x = 5
print *, x
end program
