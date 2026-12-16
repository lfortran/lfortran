program stop_06
    implicit none
    character(len=1024) :: executable
    character(len=32) :: mode

    if (command_argument_count() > 0) then
        call get_command_argument(1, mode)
        select case (trim(mode))
        case ('bare')
            print '(a)', 'before'
            stop
            print '(a)', 'after'
        case ('bare_sub')
            call do_bare_stop()
            print '(a)', 'after_sub'
        case ('zero')
            stop 0
        case ('one')
            stop 1
        case ('empty_str')
            stop ""
        case ('hello')
            stop "hello"
        case ('err')
            error stop
        case default
            error stop 99
        end select
    else
        call get_command_argument(0, executable)

        ! Bare `stop` (no stop-code): exit 0, stdout flushed, stderr empty.
        call check_case(executable, 'bare', 0, .false., '', 'before', 1)
        call check_case(executable, 'bare_sub', 0, .false., '', '', 2)

        ! Explicit stop-codes must still print `STOP <code>` to stderr.
        call check_case(executable, 'zero', 0, .true., 'STOP 0', '', 3)
        call check_case(executable, 'one', 1, .true., 'STOP 1', '', 4)
        call check_case(executable, 'empty_str', 0, .true., 'STOP', '', 5)
        call check_case(executable, 'hello', 0, .true., 'STOP hello', '', 6)

        ! Bare `error stop` must still print `ERROR STOP` to stderr and exit 1.
        call check_case(executable, 'err', 1, .true., 'ERROR STOP', '', 7)
    end if

contains

    subroutine do_bare_stop()
        stop
    end subroutine do_bare_stop

    subroutine check_case(exe, arg, expected_rc, expect_err, expected_err, &
            expected_out, err_code)
        character(len=*), intent(in) :: exe, arg, expected_err, expected_out
        integer, intent(in) :: expected_rc, err_code
        logical, intent(in) :: expect_err
        character(len=64) :: out_file, err_file
        character(len=256) :: line
        integer :: u, ios, rc, sz
        logical :: found

        out_file = 'stop_06_' // trim(arg) // '_out.txt'
        err_file = 'stop_06_' // trim(arg) // '_err.txt'

        call execute_command_line('"' // trim(exe) // '" ' // trim(arg) // &
            ' > ' // trim(out_file) // ' 2> ' // trim(err_file), &
            exitstat=rc)
        if (rc /= expected_rc) then
            print '(a,a,a,i0,a,i0)', 'case ', trim(arg), ': expected rc=', &
                expected_rc, ', got ', rc
            error stop err_code
        end if

        ! Check stdout
        line = ''
        open(newunit=u, file=trim(out_file), status='old', action='read')
        if (len(expected_out) > 0) then
            read(u, '(a)', iostat=ios) line
            if (ios /= 0 .or. trim(line) /= expected_out) then
                close(u, status='delete')
                error stop err_code
            end if
            read(u, '(a)', iostat=ios) line
            if (ios == 0) then
                ! Allow only --detect-leaks report (starts with blank line).
                if (len_trim(line) /= 0) then
                    close(u, status='delete')
                    error stop err_code
                end if
            end if
        else
            read(u, '(a)', iostat=ios) line
            if (ios == 0 .and. len_trim(line) /= 0) then
                close(u, status='delete')
                error stop err_code
            end if
        end if
        close(u, status='delete')

        ! Check stderr
        inquire(file=trim(err_file), size=sz)
        line = ''
        open(newunit=u, file=trim(err_file), status='old', action='read')
        if (expect_err) then
            found = .false.
            do
                read(u, '(a)', iostat=ios) line
                if (ios /= 0) exit
                if (trim(line) == expected_err) then
                    found = .true.
                    exit
                end if
            end do
            if (.not. found) then
                print '(a,a,a,a,a)', 'case ', trim(arg), &
                    ': did not find expected stderr line "', expected_err, '"'
                close(u, status='delete')
                error stop err_code
            end if
        else
            read(u, '(a)', iostat=ios) line
            if (ios == 0 .or. sz /= 0) then
                print '(a,a,a,i0,a,a,a)', 'case ', trim(arg), &
                    ': expected empty stderr, got size=', sz, ' line="', &
                    trim(line), '"'
                close(u, status='delete')
                error stop err_code
            end if
        end if
        close(u, status='delete')
    end subroutine check_case

end program stop_06
