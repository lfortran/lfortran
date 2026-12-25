! The integer(8) constants next to the largest value, and -2**63
program integer8_smallest_01
    use iso_fortran_env, only: int64
    implicit none
    integer(int64), parameter :: smallest = -9223372036854775808_int64
    integer(int64), parameter :: list(2) = [-9223372036854775808_8, 9223372036854775807_8]
    integer(int64) :: k = - 9223372036854775808_8
    character(24) :: s
    if (smallest /= -huge(smallest) - 1) error stop 1
    if (k /= smallest) error stop 2
    if (list(1) /= smallest .or. list(2) /= huge(k)) error stop 3
    if (list(1) + 1 /= -9223372036854775807_8) error stop 4
    if (9223372036854775806_8 /= huge(k) - 1) error stop 5
    if (9199999999999999999_8 >= huge(k)) error stop 6
    k = -9223372036854775808_8
    write (s, '(i0)') k
    if (s /= "-9223372036854775808") error stop 7
    if (k + huge(k) /= -1) error stop 8
    print *, s
end program
