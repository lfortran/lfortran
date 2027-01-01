! E and D editing with a scale factor k outside -d < k < d + 2, which leaves no
! digit to show: the field is filled with asterisks, also if it is wide.
program format_wide_field_02
    implicit none
    character(400) :: s

    write(s, '(-1P,E9.1)') 5.7d0
    if (s /= repeat("*", 9)) error stop 1
    write(s, '(-2P,D12.2)') 5.7d0
    if (s /= repeat("*", 12)) error stop 2
    write(s, '(4P,E12.2)') -5.7
    if (s /= repeat("*", 12)) error stop 3
    write(s, '(-3P,E300.2)') 5.7d0
    if (s /= repeat("*", 300)) error stop 4
    write(s, '(300P,D350.250)') 0.0d0
    if (s /= repeat("*", 350)) error stop 5

    ! The outermost scale factors that are valid
    write(s, '(-1P,E10.2)') 5.7d0
    if (s /= "  0.06E+02") error stop 6
    write(s, '(3P,E12.2)') 5.7d0
    if (s /= "    570.E-02") error stop 7
    print *, "ok"
end program
