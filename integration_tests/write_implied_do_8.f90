! An output implied-do with run-time bounds and items of different types, of
! which the character items have a length that depends on the iteration.
module write_implied_do_8_mod
    implicit none
    integer :: calls = 0
    type :: pair_t
        integer :: a, b
    end type
contains

    function name_of(i) result(r)
        integer, intent(in) :: i
        character(:), allocatable :: r
        calls = calls + 1
        r = repeat('n', i)
    end function

    subroutine check(actual, expected)
        character(*), intent(in) :: actual, expected
        if (len_trim(actual) /= len(expected) .or. actual /= expected) then
            print *, '"', trim(actual), '" /= "', expected, '"'
            error stop
        end if
    end subroutine

    subroutine internal(t, n)
        character(*), intent(in) :: t(:)
        integer, intent(in) :: n
        character(100) :: b
        type(pair_t) :: p(3)
        integer :: i, j

        write (b, '(*(i0,a,","))') (i, trim(t(i)), i=1,n)
        call check(b, '1a,2bb,3ccc,')
        write (b, '(*(i0,a,","))') (i, t(i)(1:i), i=1,n), 9, 'end'
        call check(b, '1a,2bb,3ccc,9end,')
        write (b, '(a,*(i0,a,","))') 'S', (i, t(i)(1:i), i=1,n), 9, 'end'
        call check(b, 'S1a,2bb,3ccc,9end,')
        write (b, '(*(a,i0,a,l1,","))') (trim(t(i)), i, t(i)(1:2), i > 1, i=1,n)
        call check(b, 'a1a F,bb2bbT,ccc3ccT,')
        write (b, '(*(i0,2a,","))') ((i, trim(t(i)), t(j)(1:i), i=1,j), j=1,n)
        call check(b, '1aa,1ab,2bbbb,1ac,2bbcc,3cccccc,')
        calls = 0
        write (b, '(*(i0,a,","))') (i, name_of(i)//'!', i=1,n)
        call check(b, '1n!,2nn!,3nnn!,')
        if (calls /= n) error stop
        write (b, '(*(i0,a,","))') (i, t(i)(1:i), i=1,n-3), 5, 'x'
        call check(b, '5x,')

        do i = 1, 3
            p(i) = pair_t(i, 10*i)
        end do
        write (b, '(*(a,i0,"/",i0,","))') (trim(t(i)), p(i), i=1,n)
        call check(b, 'a1/10,bb2/20,ccc3/30,')

        write (b, *) (i, trim(t(i))//';', i=1,n)
        if (index(b, '1 a;') == 0 .or. index(b, '2 bb;') == 0 .or. &
            index(b, '3 ccc;') == 0) error stop
    end subroutine

    subroutine external_file(t, n)
        character(*), intent(in) :: t(:)
        integer, intent(in) :: n
        character(80) :: line
        integer :: i, u, ios

        open (newunit=u, status='scratch', form='formatted')
        write (u, '(*(g0,","))') 'S', (i, t(i)(1:i), i=1,n), 9, 'end'
        write (u, '(i0,a,":",i0,a)') (i, trim(t(i)), i=1,n)
        rewind (u)
        read (u, '(a)') line
        call check(line, 'S,1,a,2,bb,3,ccc,9,end,')
        read (u, '(a)') line
        call check(line, '1a:2bb')
        read (u, '(a)') line
        call check(line, '3ccc:')
        read (u, '(a)', iostat=ios) line
        if (ios >= 0) error stop
        close (u)
    end subroutine

end module

program write_implied_do_8
    use write_implied_do_8_mod
    implicit none
    character(5) :: t(3) = ['a    ', 'bb   ', 'ccc  ']

    call internal(t, 3)
    call external_file(t, 3)
end program
