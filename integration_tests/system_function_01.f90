! SYSTEM as a function and as a subroutine, and EXECUTE_COMMAND_LINE, in one
! program
subroutine run(command, status)
    character(*), intent(in) :: command
    integer, intent(out) :: status
    integer :: system
    status = system(command)
end subroutine

subroutine call_only(command)
    character(*), intent(in) :: command
    call system(command)
end subroutine

program system_function_01
    implicit none
    integer :: system, status
    character(20) :: padded
    call call_only("exit 0")
    call run("exit 0", status)
    if (status /= 0) error stop 1
    call run("exit 3", status)
    if (status == 0) error stop 2
    padded = "exit 0"
    if (system(padded) /= 0) error stop 3
    if (system(trim(padded)//"4") == 0) error stop 4
    status = -1
    call execute_command_line(trim(padded), exitstat=status)
    if (status /= 0) error stop 5
    call execute_command_line("exit 5", exitstat=status)
    if (status /= 5) error stop 6
end program
