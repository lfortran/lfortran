program cmd_05
    ! Verify command-line arguments longer than 4096 bytes and more than 256 arguments
    ! are preserved without truncation by get_command_argument and get_command.
    implicit none
    integer, parameter :: LONG_LEN = 5000
    integer, parameter :: MANY_COUNT = 300
    character(len=4096) :: exe
    character(len=16) :: mode
    character(len=:), allocatable :: val, full_cmd, cmd_line
    integer :: argc, arg_len, cmd_len, st, rc, i

    argc = command_argument_count()
    if (argc == 0) then
        call get_command_argument(0, exe, arg_len, st)
        if (st /= 0 .or. arg_len <= 0) error stop 1

        ! 1. Test a single argument longer than 4096 characters
        cmd_line = '"' // trim(exe) // '" long ' // repeat('a', LONG_LEN - 1) // 'z'
        call execute_command_line(cmd_line, exitstat=rc)
        if (rc /= 0) error stop 2

        ! 2. Test more than 256 command-line arguments
        cmd_line = '"' // trim(exe) // '" many' // repeat(' x', MANY_COUNT)
        call execute_command_line(cmd_line, exitstat=rc)
        if (rc /= 0) error stop 3

        print *, "PASS"
    else
        call get_command_argument(1, mode, arg_len, st)
        if (st /= 0) error stop 10

        select case (trim(mode))
        case ('long')
            if (argc /= 2) error stop 11

            call get_command_argument(2, length=arg_len, status=st)
            if (st /= 0) error stop 12
            if (arg_len /= LONG_LEN) error stop 13

            allocate(character(len=arg_len) :: val)
            call get_command_argument(2, val, arg_len, st)
            if (st /= 0) error stop 14
            if (arg_len /= LONG_LEN) error stop 15
            if (val /= repeat('a', LONG_LEN - 1) // 'z') error stop 16

            call get_command(length=cmd_len, status=st)
            if (st /= 0) error stop 17
            if (cmd_len <= LONG_LEN) error stop 18

            allocate(character(len=cmd_len) :: full_cmd)
            call get_command(full_cmd, cmd_len, st)
            if (st /= 0) error stop 19
            if (full_cmd(cmd_len:cmd_len) /= 'z') error stop 20

        case ('many')
            if (argc /= MANY_COUNT + 1) error stop 21
            allocate(character(len=4) :: val)
            do i = 2, MANY_COUNT + 1
                call get_command_argument(i, val, arg_len, st)
                if (st /= 0 .or. arg_len /= 1 .or. trim(val) /= 'x') error stop 22
            end do

        case default
            error stop 99
        end select
    end if
end program cmd_05
