program ilp64_cmd_env_01
    implicit none
    integer :: i, length, status
    character(len=512) :: val

    if (kind(i) /= 8) error stop 1

    i = 0
    call get_command_argument(i, val, length, status)
    if (status /= 0 .and. status /= -1) error stop 2
    if (length <= 0) error stop 3

    call get_environment_variable("PATH", val, length, status)
    if (status /= 0 .and. status /= -1) error stop 4
    if (length <= 0) error stop 5

    call get_environment_variable("LFORTRAN_NONEXISTENT_VAR_12345", val, length, status)
    if (status /= 1) error stop 6
    if (length /= 0) error stop 7

    print *, "ok"
end program
