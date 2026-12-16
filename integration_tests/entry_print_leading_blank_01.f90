! List-directed output with --print-leading-space in a procedure with ENTRY
! must emit exactly one leading blank per record (#15027).
subroutine entry_print_leading_blank_01_write(u)
    implicit none
    integer, intent(in) :: u
    write(u, *) 'in s'
    write(u, *) 'x'
    return
    entry entry_print_leading_blank_01_e_write(u)
    write(u, *) 'in e'
end subroutine

subroutine entry_print_leading_blank_01_print()
    implicit none
    print *, 'in s'
    print *, 'x'
    return
    entry entry_print_leading_blank_01_e_print()
    print *, 'in e'
end subroutine

program entry_print_leading_blank_01
    implicit none
    interface
        subroutine entry_print_leading_blank_01_write(u)
            integer, intent(in) :: u
        end subroutine
        subroutine entry_print_leading_blank_01_e_write(u)
            integer, intent(in) :: u
        end subroutine
        subroutine entry_print_leading_blank_01_print()
        end subroutine
        subroutine entry_print_leading_blank_01_e_print()
        end subroutine
    end interface
    integer :: u

    open(newunit=u, status='scratch', form='formatted')
    call entry_print_leading_blank_01_write(u)
    call entry_print_leading_blank_01_e_write(u)
    rewind(u)
    call check_record(u, ' in s')
    call check_record(u, ' x')
    call check_record(u, ' in e')
    close(u)

    call entry_print_leading_blank_01_print()
    call entry_print_leading_blank_01_e_print()
contains
    subroutine check_record(unit, expected)
        integer, intent(in) :: unit
        character(len=*), intent(in) :: expected
        character(len=32) :: buf
        integer :: n, ios
        buf = '?'
        read(unit, '(a)', advance='no', size=n, iostat=ios) buf
        if (n /= len(expected)) error stop 1
        if (buf(1:n) /= expected) error stop 2
    end subroutine
end program
