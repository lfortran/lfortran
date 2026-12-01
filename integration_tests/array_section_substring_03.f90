program array_section_substring_03
    ! Zero-length substrings of sections of a named constant
    implicit none
    character(len=3), parameter :: a(4) = ["dog", "cat", "eel", "cow"]
    character(*), parameter :: x(*) = a(2:2)(3:1)
    character(*), parameter :: y(*) = a(2:1)(3:1)
    character(*), parameter :: z(*) = a(:)(5:2)
    character(len=3) :: v(4) = "abc"
    if (size(x) /= 1 .or. len(x) /= 0) error stop
    if (size(y) /= 0 .or. len(y) /= 0) error stop
    if (size(z) /= 4 .or. len(z) /= 0) error stop
    if (.not. all(a(:)(3:1) == "")) error stop
    if (size(v(:)(3:1)) /= 4 .or. len(v(:)(3:1)) /= 0) error stop
    print *, size(x), len(x), size(y), size(z), a(:)(3:1) == ""
end program array_section_substring_03
