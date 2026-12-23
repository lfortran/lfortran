! Every character item of an output implied-do keeps its own length: the items
! of one loop do not share a length, unlike the elements of an array.
module write_implied_do_7_mod
    implicit none
    integer :: calls = 0
    type :: text_t
        character(:), allocatable :: s
    end type
contains

    function deferred_len(n) result(r)
        integer, intent(in) :: n
        character(:), allocatable :: r
        calls = calls + 1
        r = repeat('y', n)
    end function

    function argument_len(n) result(r)
        integer, intent(in) :: n
        character(n) :: r
        calls = calls + 1
        r = repeat('x', n)
    end function

    subroutine check(actual, expected)
        character(*), intent(in) :: actual, expected
        if (len_trim(actual) /= len(expected)) then
            print *, '"', trim(actual), '" /= "', expected, '"'
            error stop
        end if
        if (actual /= expected) then
            print *, '"', trim(actual), '" /= "', expected, '"'
            error stop
        end if
    end subroutine

    subroutine formatted(t, n)
        character(*), intent(in) :: t(:)
        integer, intent(in) :: n
        character(80) :: b, records(4)
        type(text_t) :: c(3)
        integer :: i, j

        write (b, '(*(a,","))') (t(i)(1:i), i=1,n)
        call check(b, 'a,bb,ccc,')
        write (b, '(*(a,","))') (t(i)(1:i), i=n,1,-1)
        call check(b, 'ccc,bb,a,')
        write (b, '(*(a,","))') (t(i)(2:i), i=1,n)
        call check(b, ',b,cc,')
        write (b, '(*(a,","))') (trim(t(i)), i=1,n)
        call check(b, 'a,bb,ccc,')
        write (b, '(*(a,","))') (trim(t(i))//'|', i=1,n)
        call check(b, 'a|,bb|,ccc|,')
        write (b, '(*(a,","))') (repeat('ab', i), i=1,n)
        call check(b, 'ab,abab,ababab,')
        ! All items have one length known only at run time
        write (b, '(*(a,","))') (t(i), i=1,n)
        call check(b, 'a    ,bb   ,ccc  ,')
        write (b, '(*(a,","))') (t(i)(1:n), i=1,n)
        call check(b, 'a  ,bb ,ccc,')
        write (b, '(*(a,","))') (t(i)(1:i), t(i), i=1,n)
        call check(b, 'a,a    ,bb,bb   ,ccc,ccc  ,')
        do i = 1, 3
            c(i)%s = repeat('q', i)
        end do
        write (b, '(*(a,","))') (c(i)%s, i=1,n)
        call check(b, 'q,qq,qqq,')

        ! Other items around the loop, and loops without iterations
        write (b, '(a,i0,*(a))') '<', 7, (t(i)(1:i), i=1,n), '>', 'end'
        call check(b, '<7abbccc>end')
        write (b, '(*(a,","))') 's', (t(i)(1:i), i=1,n-3), 'e', &
            (t(i)(1:i), i=2,n)
        call check(b, 's,e,bb,ccc,')

        ! Nested loops
        write (b, '(*(a,","))') ((t(j)(1:i), i=1,j), j=1,n)
        call check(b, 'a,b,bb,c,cc,ccc,')
        write (b, '(*(a,","))') ('<', (t(j)(1:i), i=1,j), '>', j=1,n)
        call check(b, '<,a,>,<,b,bb,>,<,c,cc,ccc,>,')
        write (b, '(*(a,","))') ((t(j)(1:i), j=1,2), i=1,n)
        call check(b, 'a,b,a ,bb,a  ,bb ,')

        ! Format reversion starts a new record, a new iteration does not
        records = ''
        write (records, '(a,"-",a)') (t(i)(1:i), i=1,n), 'q', 'r'
        call check(records(1), 'a-bb')
        call check(records(2), 'ccc-q')
        call check(records(3), 'r-')
        call check(records(4), '')
    end subroutine

    subroutine function_items(n)
        integer, intent(in) :: n
        character(80) :: b
        integer :: i

        calls = 0
        write (b, '(*(a,","))') (deferred_len(i), i=1,n)
        call check(b, 'y,yy,yyy,')
        if (calls /= 3) error stop
        calls = 0
        write (b, '(*(a,","))') (argument_len(i), i=1,n)
        call check(b, 'x,xx,xxx,')
        if (calls /= 3) error stop
        calls = 0
        write (b, '(*(a,","))') (deferred_len(i)//'/'//argument_len(i), i=1,n)
        call check(b, 'y/x,yy/xx,yyy/xxx,')
        if (calls /= 6) error stop
        calls = 0
        write (b, *) (deferred_len(i)//';', i=1,n)
        call check(adjustl(b), 'y;yy;yyy;')
        if (calls /= 3) error stop
        calls = 0
        write (b, '(*(a,","))') (deferred_len(i), i=1,3)
        call check(b, 'y,yy,yyy,')
        if (calls /= 3) error stop
    end subroutine

    function list_directed(t, n) result(b)
        character(*), intent(in) :: t(:)
        integer, intent(in) :: n
        character(80) :: b
        integer :: i, j

        write (b, *) (t(i)(1:i), i=1,n), '>'
        call check(adjustl(b), 'abbccc>')
        write (b, *) ((t(i)(1:i), i=1,j), '/', trim(t(j)), j=1,n-1)
        call check(adjustl(b), 'a/aabb/bb')
        write (b, *) '<', (trim(t(i))//'|', i=1,3)
        call check(adjustl(b), '<a|bb|ccc|')
        write (b, *) '<', (trim(t(i))//'|', i=1,size(t)), '>'
    end function

    subroutine external_files(t, n)
        character(*), intent(in) :: t(:)
        integer, intent(in) :: n
        character(80) :: line
        character(12) :: record
        integer :: i, j, u, ios

        open (newunit=u, status='scratch', form='formatted')
        write (u, '(a,":",a)') (t(i)(1:i), i=1,n), 'last'
        write (u, *) (trim(t(i))//'|', i=1,n)
        write (u, '(*(a,","))') 's', ((t(j)(1:i), i=1,j), j=1,n), 'e'
        rewind (u)
        read (u, '(a)') line
        call check(line, 'a:bb')
        read (u, '(a)') line
        call check(line, 'ccc:last')
        read (u, '(a)') line
        call check(adjustl(line), 'a|bb|ccc|')
        read (u, '(a)') line
        call check(line, 's,a,b,bb,c,cc,ccc,e,')
        read (u, '(a)', iostat=ios) line
        if (ios >= 0) error stop
        close (u)

        open (newunit=u, status='scratch', form='unformatted')
        write (u) '<', (t(i)(1:i), i=1,n), (trim(t(i))//'|', i=1,1), '>', 'zz'
        calls = 0
        write (u) (deferred_len(i), i=1,n), (argument_len(i), i=1,3)
        if (calls /= 6) error stop
        rewind (u)
        read (u) record
        if (record /= '<abbccca|>zz') error stop
        read (u) record
        if (record /= 'yyyyyyxxxxxx') error stop
        close (u)
    end subroutine

end module

program write_implied_do_7
    use write_implied_do_7_mod
    implicit none
    integer, parameter :: many = 300
    character(5) :: t(3) = ['a    ', 'bb   ', 'ccc  ']
    character(5) :: w(many)
    character(80) :: b
    character(1000) :: long
    integer :: i, n

    write (b, '(3(a,","))') (t(i)(1:i), i=1,3)
    call check(b, 'a,bb,ccc,')
    n = 3
    write (b, '(3(a,","))') (t(i)(1:i), i=1,n)
    call check(b, 'a,bb,ccc,')
    if (i /= 4) error stop

    ! Loops too long to be expanded at compile time
    w = 'zz'
    write (long, '(*(a))') (w(i)(1:1 + mod(i, 2)), i=1,many)
    if (long /= repeat('z', 450)) error stop
    write (long, '(*(a))') (w(i)(1:1 + mod(i, 2)), i=1,300), '.'
    if (long /= repeat('z', 450)//'.') error stop

    call formatted(t, 3)
    call function_items(3)
    b = list_directed(t, 3)
    call check(adjustl(b), '<a|bb|ccc|>')
    call external_files(t, 3)
end program
