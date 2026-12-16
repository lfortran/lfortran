program format_127
    implicit none
    character(len=200) :: s
    real(8) :: a(2)
    integer :: b(5)
    a = [1.0d0, 2.0d0]
112 format(A14, 999999999(:, ',', f13.3))
    write(s, 112) 'hello', a
    print *, trim(s)
    if (trim(s) /= '         hello,        1.000,        2.000') error stop

    write(s, '(999999999F8.2)') a
    print *, trim(s)
    if (trim(s) /= '    1.00    2.00') error stop

    b = [1, 2, 3, 4, 5]
    write(s, '(A3, 2(I3))') 'hi:', b(1:2)
    print *, trim(s)
    if (trim(s) /= 'hi:  1  2') error stop
end program format_127
