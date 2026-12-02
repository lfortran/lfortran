program array_section_substring_05
    ! Array constructors around substrings of sections of a named constant
    implicit none
    character(len=3), parameter :: pw(3) = ["dog", "cat", "dot"]
    integer, parameter :: np = 2
    character(len=1), parameter :: z(*) = [pw(:)(1:1), "x"]
    logical :: m4(4), m3(3)
    if (size(z) /= 4) error stop
    if (z(1) /= "d" .or. z(2) /= "c" .or. z(3) /= "d" .or. z(4) /= "x") error stop
    m4 = [pw(:)(1:1), "x"] == "d"
    if (.not. m4(1) .or. m4(2) .or. .not. m4(3) .or. m4(4)) error stop
    m3 = [pw(:)(1:1)] == "d"
    if (.not. m3(1) .or. m3(2) .or. .not. m3(3)) error stop
    if (any(lbound([pw(:)(1:1)]) /= 1)) error stop
    if (any(ubound([pw(:)(1:1), "x"]) /= 4)) error stop
    if (size([pw(1:np)(1:1), "x"]) /= 3) error stop
    if (count([pw(1:np)(2:2), "o"] == "o") /= 2) error stop
    print *, size(z), z, [pw(:)(1:1), "x"] == "d"
end program array_section_substring_05
