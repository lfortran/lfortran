! Every character item of an output implied DO loop is written at its own
! length: items that are arrays, sections whose length changes with the loop,
! and function results.
module implied_do_mixed_items_02_m
    implicit none
    integer :: calls = 0
contains
    function stars(k) result(s)
        integer, intent(in) :: k
        character(:), allocatable :: s
        calls = calls + 1
        s = repeat('*', k)
    end function

    function rows(k) result(s)
        integer, intent(in) :: k
        character(k) :: s(2)
        calls = calls + 1
        s(1) = repeat('+', k)
        s(2) = repeat('-', k)
    end function
end module

program implied_do_mixed_items_02
    use implied_do_mixed_items_02_m
    implicit none
    character(3) :: w(2) = ['abc', 'xyz']
    character(5) :: names(2, 2)
    character(:), allocatable :: d(:)
    character(100) :: line
    integer :: i, j, n, u

    n = 2
    names = reshape(['ab   ', 'cde  ', 'f    ', 'ghijk'], [2, 2])
    allocate (character(2) :: d(2))
    d = ['pq', 'rs']

    write (line, '(*(a,","))') ('|', w, i=1, n)
    if (line /= '|,abc,xyz,|,abc,xyz,') error stop 1
    write (line, '(*(a,","))') (w, '|', i=1, n)
    if (line /= 'abc,xyz,|,abc,xyz,|,') error stop 2
    write (line, '(*(a,","))') (w, 'long', d, i=1, n)
    if (line /= 'abc,xyz,long,pq,rs,abc,xyz,long,pq,rs,') error stop 3
    write (line, '(*(a,","))') (w(:)(1:i), i=1, n + 1)
    if (line /= 'a,x,ab,xy,abc,xyz,') error stop 4
    write (line, '(*(a,","))') (w(n:1:-1)//'!', trim(names(i, 1)), i=1, n)
    if (line /= 'xyz!,abc!,ab,xyz!,abc!,cde,') error stop 5

    calls = 0
    write (line, '(*(a,","))') (stars(i), i=0, n + 1)
    if (line /= ',*,**,***,') error stop 6
    if (calls /= 4) error stop 7
    write (line, '(*(a,","))') (rows(i), i=1, n)
    if (line /= '+,-,++,--,') error stop 8
    if (calls /= 6) error stop 9

    write (line, '(*(a,","))') (i*0 + 1 == 1, w, i=1, 0), &
        ((trim(names(j, i)), names(j, i)(1:j), j=1, n), i=1, n)
    if (line /= 'ab,a,cde,cd,f,f,ghijk,gh,') error stop 10
    write (line, '(*(i0,2a,","))') (i, w(:)(3 - i:3), i=1, n)
    if (line /= '1bcyz,2abcxyz,') error stop 11

    ! Sections of substrings, with constant bounds
    write (line, '(*(a,","))') (w(:)(1:i), i=1, 3)
    if (line /= 'a,x,ab,xy,abc,xyz,') error stop 13
    write (line, '(*(g0,","))') (w(i:)(i:2), i, i=1, 2)
    if (line /= 'ab,xy,1,y,2,') error stop 14

    ! Adjacent character values are not separated by list-directed output
    open (newunit=u, status='scratch')
    write (u, *) ('|', w, i=1, n), 'e'
    rewind (u)
    read (u, '(a)') line
    if (adjustl(line) /= '|abcxyz|abcxyze') error stop 12
    close (u)
end program
