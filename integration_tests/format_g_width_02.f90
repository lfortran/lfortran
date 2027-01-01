program format_g_width_02
! Gw.dE0 editing: a value that is written as with F editing is followed by 4
! blanks, as for Gw.d (F2023 13.7.5.2.3), whatever the exponent would need.
implicit none

! 5-4 = 1 column is not enough for .1
call check4("(g5.1e0,a)", 0.15, "*****|")
call check8("(g5.1e0,a)", 0.15d0, "*****|")
call check16("(g5.1e0,a)", 0.15_16, "*****|")

! The zero before the decimal point does not fit
call check4("(g7.2e0,a)", 0.25, ".25    |")
call check8("(g7.2e0,a)", 0.25d0, ".25    |")
call check16("(g7.2e0,a)", 0.25_16, ".25    |")
call check4("(g8.2e0,a)", -0.25, "-.25    |")
call check8("(g8.2e0,a)", -0.25d0, "-.25    |")
call check16("(g8.2e0,a)", -0.25_16, "-.25    |")
call check4("(g8.3e0,a)", -1.5, "********|")
call check8("(g8.3e0,a)", -1.5d0, "********|")
call check16("(g8.3e0,a)", -1.5_16, "********|")

! There is room
call check4("(g12.3e0,a)", 1.5, "    1.50    |")
call check8("(g12.3e0,a)", 1.5d0, "    1.50    |")
call check16("(g12.3e0,a)", 1.5_16, "    1.50    |")
call check4("(g12.3e0,a)", 0.0, "    0.00    |")
call check8("(g12.3e0,a)", 0.d0, "    0.00    |")
call check16("(g12.3e0,a)", 0.0_16, "    0.00    |")

! With an exponent
call check4("(g12.3e0,a)", -2.5e30, "  -0.250E+31|")
call check8("(g12.3e0,a)", -2.5d30, "  -0.250E+31|")
call check16("(g12.3,a)", -2.5e30_16, "  -0.250E+31|")
call check8("(g12.3e0,a)", 2.5d-200, "  0.250E-199|")
call check16("(g12.3e3,a)", 2.5e-200_16, "  0.250E-199|")

contains

    subroutine check4(fmt, x, expected)
    character(*), intent(in) :: fmt, expected
    real(4), intent(in) :: x
    character(20) :: s
    write(s, fmt) x, "|"
    call compare(fmt, s, expected)
    end subroutine

    subroutine check8(fmt, x, expected)
    character(*), intent(in) :: fmt, expected
    real(8), intent(in) :: x
    character(20) :: s
    write(s, fmt) x, "|"
    call compare(fmt, s, expected)
    end subroutine

    subroutine check16(fmt, x, expected)
    character(*), intent(in) :: fmt, expected
    real(16), intent(in) :: x
    character(20) :: s
    write(s, fmt) x, "|"
    call compare(fmt, s, expected)
    end subroutine

    subroutine compare(fmt, s, expected)
    character(*), intent(in) :: fmt, s, expected
    if (s /= expected) then
        print *, fmt, " gave ", s, " instead of ", expected
        error stop
    end if
    end subroutine

end program
