program line_continuation_08
! A preprocessor line marker between continuation lines (as written by cpp
! for an #include in the middle of a statement) is not part of the
! statement, not even inside a continued character literal.
implicit none
character(*), parameter :: s1 = "abc&
# 3 "cont.F90"
    & def"
character(*), parameter :: s2 = 'abc&
# 3 "cont.F90"
    & def'
character(*), parameter :: s3 = "abc&
# 3
    & def"
character(*), parameter :: s4 = "abc&
# 3 "cont.F90"
! comment
    & def"
integer :: i, j
i = 1 + &
# 3 "cont.F90"
    & 2
j = 40 + &
# 3 "cont.F90"
! comment

    2
if (s1 /= "abc def") error stop
if (s2 /= "abc def") error stop
if (s3 /= "abc def") error stop
if (s4 /= "abc def") error stop
if (i /= 3) error stop
if (j /= 42) error stop
print *, s1, i, j
end program
