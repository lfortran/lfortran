program modules_99
    ! Under separate compilation, only the units that use a procedure of a
    ! used module evaluate the declarations of its dummy arguments and
    ! result (#19708).
    use modules_99_m1, only: trimmed, ones
    use modules_99_m2, only: twice
    use modules_99_m3, only: total
    implicit none
    character(len=10) :: s
    s = "  abc  "
    if (twice(3) /= 6) error stop
    if (total(s) /= 11) error stop
    if (trimmed(s) /= "abc") error stop
    if (len(trimmed(s)) /= 3) error stop
    if (size(ones(s)) /= 3) error stop
    if (sum(ones(s)) /= 3) error stop
    print *, "ok"
end program
