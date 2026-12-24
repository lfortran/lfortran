! FORMAT labels are local to a procedure, also in one with ENTRY points.
subroutine entry_37_sub(u, i, s)
    implicit none
    integer, intent(in) :: u, i
    character(*), intent(in) :: s
    write (u, 10) i
    return
    entry entry_37_sub_a(u, s)
    write (u, 20) s
    write (u, 10) 7
    return
    entry entry_37_sub_b(u)
    write (u, 30)
10  format ('sub ', i3)
20  format ('entry a ', a)
30  format ('entry b')
end subroutine

subroutine entry_37_next(u, s)
    implicit none
    integer, intent(in) :: u
    character(*), intent(in) :: s
    write (u, 10) s
    write (u, 20) 2.5
10  format ('next ', a)
20  format ('next ', f4.1)
end subroutine

integer function entry_37_fun(u)
    implicit none
    integer, intent(in) :: u
    integer :: entry_37_fun_a, k
    read (u, 10) k
    entry_37_fun = k
    return
    entry entry_37_fun_a(u)
    read (u, 20) k
    entry_37_fun_a = k
10  format (i2)
20  format (2x, i3)
end function

program entry_37
    implicit none
    integer, external :: entry_37_fun, entry_37_fun_a
    integer :: u

    open (newunit=u, status='scratch')
    call entry_37_sub(u, 42, '')
    call entry_37_sub_a(u, 'xyz')
    call entry_37_sub_b(u)
    call entry_37_next(u, 'abc')
    rewind (u)
    call check('sub  42')
    call check('entry a xyz')
    call check('sub   7')
    call check('entry b')
    call check('next abc')
    call check('next  2.5')

    rewind (u)
    write (u, '(a)') '12345', '12345'
    rewind (u)
    if (entry_37_fun(u) /= 12) error stop
    if (entry_37_fun_a(u) /= 345) error stop
    close (u)
    print *, "ok"
contains
    subroutine check(expected)
        character(*), intent(in) :: expected
        character(40) :: line
        read (u, '(a)') line
        if (line /= expected) then
            print *, "got: ", trim(line), ", expected: ", expected
            error stop
        end if
    end subroutine
end program
