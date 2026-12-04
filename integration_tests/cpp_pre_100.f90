# 1 "cpp_pre_100.F90.fypp"
program cpp_pre_100
! Line markers written by cpp or fypp (`# N "file" flags`, bare `# N`)
! and `#line` directives are accepted silently, with and without --cpp.
# 4 "cpp_pre_100.F90.fypp"
implicit none
integer :: i
#line 7 "cpp_pre_100.F90.fypp"
i = 1
# 9
i = i + 1
#  11   "cpp_pre_100.F90.fypp"
i = i + 1
# 1 "cpp_pre_100.h" 1 3
i = i + 1
# 13 "cpp_pre_100.F90.fypp" 2
if (i /= 4) error stop
print *, i
end program
