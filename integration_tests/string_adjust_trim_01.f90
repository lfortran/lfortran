program string_adjust_trim_01
    implicit none
    character(len=20) :: s, fname, str
    character(len=:), allocatable :: dyn

    s = adjustl(trim('.dat'))
    if (trim(s) /= '.dat') error stop
    if (adjustl(trim('.dat')) /= '.dat') error stop

    s = adjustl(trim('abc'))
    if (trim(s) /= 'abc') error stop

    s = adjustr(trim('abc'))
    if (trim(s) /= 'abc') error stop

    ! Leading and trailing spaces: trim('  abc  ') -> '  abc' (len 5)
    if (adjustl(trim('  abc  ')) /= 'abc  ') error stop
    if (len(adjustl(trim('  abc  '))) /= 5) error stop
    if (adjustr(trim('  abc  ')) /= '  abc') error stop
    if (len(adjustr(trim('  abc  '))) /= 5) error stop

    ! Trailing spaces only: trim('abc  ') -> 'abc' (len 3)
    if (adjustr(trim('abc  ')) /= 'abc') error stop
    if (len(adjustr(trim('abc  '))) /= 3) error stop

    ! All spaces: trim('   ') -> '' (len 0)
    if (len(adjustl(trim('   '))) /= 0) error stop
    if (len(adjustr(trim('   '))) /= 0) error stop

    ! Deferred-length allocatable assignment
    dyn = adjustl(trim('  abc  '))
    if (len(dyn) /= 5) error stop
    if (dyn /= 'abc  ') error stop

    dyn = adjustr(trim('  abc  '))
    if (len(dyn) /= 5) error stop
    if (dyn /= '  abc') error stop

    ! Concatenation pattern from Quantum ESPRESSO
    fname = '  prefix  '
    str = '   0'
    s = adjustl(trim(fname)) // trim(adjustl(trim(str))) // adjustl(trim('.dat'))
    if (trim(s) /= 'prefix  0.dat') error stop
end program string_adjust_trim_01
