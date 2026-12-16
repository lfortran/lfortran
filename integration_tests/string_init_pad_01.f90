module string_init_pad_01_mod
    implicit none
    character(5) :: mod_s = "abc"
    character(2) :: mod_t = "abc"
    character(5), parameter :: mod_p = "abc"
end module

program string_init_pad_01
    use string_init_pad_01_mod
    implicit none
    character(5), parameter :: p1 = "abc"
    character(2), parameter :: p2 = "abc"
    character(5) :: s1 = "abc"
    character(2) :: s2 = "abc"
    character(5) :: s3 = "a" // "b"
    character(5) :: s4 = ""
    character(0) :: s5 = "abc"
    character(5) :: s6 = p2

    if (mod_s // "|" /= "abc  |") error stop 1
    if (mod_t // "|" /= "ab|") error stop 2
    if (mod_p // "|" /= "abc  |") error stop 3
    if (p1 // "|" /= "abc  |") error stop 4
    if (p2 // "|" /= "ab|") error stop 5
    if (s1 // "|" /= "abc  |") error stop 6
    if (s2 // "|" /= "ab|") error stop 7
    if (s3 // "|" /= "ab   |") error stop 8
    if (s4 // "|" /= "     |") error stop 9
    if (s5 // "|" /= "|") error stop 10
    if (s6 // "|" /= "ab   |") error stop 11

    s1 = "xy"
    if (s1 // "|" /= "xy   |") error stop 12

    print *, "ok"
end program
