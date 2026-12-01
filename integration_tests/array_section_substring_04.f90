program array_section_substring_04
    ! LBOUND and UBOUND of substrings of sections of a named constant
    implicit none
    character(len=3), parameter :: words(3) = ["dog", "cat", "dot"]
    character(len=3) :: plain(3) = ["dog", "cat", "dot"]
    integer :: lb(1), ub(1)
    lb = lbound(words(2:3)(1:1))
    ub = ubound(words(:)(2:3))
    if (lb(1) /= 1 .or. ub(1) /= 3) error stop
    if (any(lbound(words(3:1:-1)(1:1)) /= 1)) error stop
    if (any(ubound(words(2:3)(1:1)) /= 2)) error stop
    if (any(ubound(plain(2:3)(1:1)) /= 2)) error stop
    print *, lbound(words(2:3)(1:1)), ubound(words(:)(2:3)), lb, ub
end program array_section_substring_04
