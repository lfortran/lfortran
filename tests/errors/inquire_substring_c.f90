program inquire_substring_c
    ! The C and C++ backends cannot store a character specifier of inquire
    ! into a substring yet.
    implicit none
    character(12) :: frm
    frm = ""
    inquire(unit=73, form=frm(1:9))
    if (frm(1:9) /= "UNDEFINED") error stop
end program
