module format_dollar_01_m
    implicit none
    integer :: calls = 0
contains
    function row_format(n) result(f)
        integer, intent(in) :: n
        character(:), allocatable :: f
        calls = calls + 1
        allocate(character(8) :: f)
        write(f, '(a,i0,a)') '(', n, 'i3,$)'
    end function

    subroutine check(u, expected)
        integer, intent(in) :: u
        character(*), intent(in) :: expected
        character(60) :: line
        read(u, '(a)') line
        if (line /= expected) then
            print *, 'expected: ', expected
            print *, 'got:      ', trim(line)
            error stop
        end if
    end subroutine
end module

! The `$` edit descriptor (a common extension) in a format that is only known
! at run time keeps the record open, as it does in a literal format.
program format_dollar_01
    use format_dollar_01_m
    implicit none
    character(20) :: f, formats(2)
    character(:), allocatable :: g
    character(8) :: s
    integer :: u, i, k, x(3), ios
    real(8) :: r(6)

    x = [1, 2, 3]
    r = [1, 2, 3, 4, 5, 6]
    k = 3
    open(newunit=u, status='scratch', action='readwrite')

    ! A variable with trailing blanks, and other character expressions
    f = '(2i3,$)'
    write(u, f) 1, 2
    write(u, trim(f)) 3, 4
    write(u, '(' // f(2:5) // '$ )') 5, 6
    g = trim(f)
    write(u, g) 7, 8
    formats = f
    write(u, formats(2)) 9, 10
    write(u, '(a)') '|'

    ! A function result, evaluated once
    write(u, row_format(2)) 1, 2
    if (calls /= 1) error stop
    write(u, '(a)') '|'

    ! Array, section and implied-do items
    write(f, '(a,i0,a)') '(', k, 'f5.1,$)'
    write(u, f) r(1:k)
    write(u, f) (r(i), i = 4, 6)
    write(u, '(a)') '|'
    f = '(3i3,$)'
    write(u, f) x
    write(u, f) (x(i) + 1, i = 1, k)
    write(u, '(a)') '|'

    ! After `/` only the last record stays open
    f = '(i3,/,i3,$)'
    write(u, f) 1, 2
    write(u, '(a)') '|'

    ! `$` in a character literal or a Hollerith constant is text
    f = '("$",i2,''$'')'
    write(u, f) 1
    f = '(1h$,i2)'
    write(u, f) 2

    ! `$` has no effect if the format ends before it
    f = '(i3,:,$)'
    write(u, f) 1
    f = '(i3,i3,$)'
    write(u, f) 2
    write(u, '(i3,:,$)') 3

    ! The next statement ends its record as usual
    f = '(i3,$)'
    write(u, f, iostat=ios) 1
    if (ios /= 0) error stop
    f = '(i3)'
    write(u, f) 2
    write(u, f) 3

    ! `$` wins over advance='yes', and is allowed with advance='no'
    f = '(i3,$)'
    write(u, f, advance='yes') 1
    write(u, f, advance='no') 2
    write(u, '(a)') '|'

    ! Literal formats and FORMAT statements
    write(u, '(i3,$)') 1
    write(u, 10) 2
    write(u, '(a)') '|'
10  format(i3,$)

    ! No effect on an internal file
    f = '(i3,$)'
    write(s, f) 7
    if (s /= '  7') error stop

    rewind(u)
    call check(u, '  1  2  3  4  5  6  7  8  9 10|')
    call check(u, '  1  2|')
    call check(u, '  1.0  2.0  3.0  4.0  5.0  6.0|')
    call check(u, '  1  2  3  2  3  4|')
    call check(u, '  1')
    call check(u, '  2|')
    call check(u, '$ 1$')
    call check(u, '$ 2')
    call check(u, '  1')
    call check(u, '  2')
    call check(u, '  3')
    call check(u, '  1  2')
    call check(u, '  3')
    call check(u, '  1  2|')
    call check(u, '  1  2|')
    read(u, '(a)', iostat=ios) s
    if (ios >= 0) error stop
    close(u)

    ! Standard output
    f = '(2i3,$)'
    write(*, f) 1, 2
    print f, 3, 4
    write(6, trim(f)) 5, 6
    print '(a)', '|'
end program
