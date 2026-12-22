program format_132
    implicit none
    character(len=64) :: strtmp

    write(strtmp, '(i0":"i0" ")') 2, 10
    if (trim(strtmp) /= '2:10') error stop 1

    write(strtmp, '("x="i0)') 42
    if (trim(strtmp) /= 'x=42') error stop 2

    write(strtmp, '(i0" "f6.2)') 7, 3.25
    if (trim(strtmp) /= '7   3.25') error stop 3

    write(strtmp, "('a='i0' b='f4.1)") 5, 1.5
    if (trim(strtmp) /= 'a=5 b= 1.5') error stop 4

    write(strtmp, '(i0"-"i0"-"i0)') 2026, 4, 15
    if (trim(strtmp) /= '2026-4-15') error stop 5

    write(strtmp, '("a""b="i0"!")') 9
    if (trim(strtmp) /= 'a"b=9!') error stop 6

    print *, "ok"
end program format_132
