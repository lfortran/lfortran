program array_section_substring_01
    ! Compile-time value of a substring of a section of a named constant
    implicit none
    character(len=3), parameter :: words(3) = ["dog", "cat", "eel"]
    character(len=3), parameter :: grid(2,2) = reshape(["dog", "cat", "eel", "cow"], [2,2])
    character(len=3), parameter :: shifted(0:2) = ["dog", "cat", "eel"]
    character(len=1), parameter :: rev(3) = words(3:1:-1)(1:1)
    character(len=2), parameter :: row2(2) = grid(2,:)(2:3)
    character(len=1), parameter :: col2(2) = grid(:,2)(1:1)
    character(len=1), parameter :: back(2) = shifted(2:0:-2)(3:3)
    character(len=1), parameter :: fwd(3) = shifted(:)(1:1)
    if (rev(1) /= "e" .or. rev(2) /= "c" .or. rev(3) /= "d") error stop
    if (row2(1) /= "at" .or. row2(2) /= "ow") error stop
    if (col2(1) /= "e" .or. col2(2) /= "c") error stop
    if (back(1) /= "l" .or. back(2) /= "g") error stop
    if (fwd(1) /= "d" .or. fwd(2) /= "c" .or. fwd(3) /= "e") error stop
    print *, rev, " ", row2, " ", col2, " ", back, " ", fwd
end program array_section_substring_01
