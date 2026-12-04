module array_size_mismatch_argnum_01_mod
    implicit none
    type :: t
        integer :: n = 2
    end type t
contains
    subroutine s(a, b, w, e, x, d)
        type(t), intent(in) :: a
        integer, intent(in) :: b
        real, intent(in) :: w(:)
        real, intent(in) :: e(:)
        complex, intent(inout) :: x(3, a%n)
        type(t), intent(inout) :: d
        x = (0.0, 0.0)
    end subroutine s

    subroutine explicit_shape(a, b, w, e, x, d)
        type(t), intent(in) :: a
        integer, intent(in) :: b
        real, intent(in) :: w(1)
        real, intent(in) :: e(1)
        complex, intent(inout) :: x(3, a%n)
        type(t), intent(inout) :: d
        x = (0.0, 0.0)
    end subroutine explicit_shape

    subroutine one_assumed(a, b, w, e, x, d)
        type(t), intent(in) :: a
        integer, intent(in) :: b
        real, intent(in) :: w(1)
        real, intent(in) :: e(:)
        complex, intent(inout) :: x(3, a%n)
        type(t), intent(inout) :: d
        x = (0.0, 0.0)
    end subroutine one_assumed

    subroutine rank2(w, x)
        real, intent(in) :: w(:,:)
        complex, intent(inout) :: x(3)
        x = (0.0, 0.0)
    end subroutine rank2

    subroutine plain(x)
        complex, intent(inout) :: x(6)
        x = (0.0, 0.0)
    end subroutine plain
end module array_size_mismatch_argnum_01_mod

program array_size_mismatch_argnum_01
    ! The size check stops the process, so a child run captures the message.
    use iso_fortran_env, only: compiler_version, compiler_options
    use array_size_mismatch_argnum_01_mod
    implicit none
    character(len=4096) :: executable, which, options, version
    logical :: checks

    if (command_argument_count() > 0) then
        call get_command_argument(1, which)
        call run_mismatch(trim(which))
    else
        version = compiler_version()
        options = compiler_options()
        checks = index(version, "LFortran") > 0 .and. .not. &
            (index(options, "--fast") > 0 .and. index(options, "--fast-safe") == 0)
        call run_matching()
        if (checks) then
            call get_command_argument(0, executable)
            call check_case(executable, "posted", &
                "runtime error: Array size mismatch in subroutine 's'. " // &
                "Tried to match size 1 of argument number 5, but expected size is 6", 11)
            call check_case(executable, "explicit", &
                "runtime error: Array size mismatch in subroutine 'explicit_shape'. " // &
                "Tried to match size 1 of argument number 5, but expected size is 6", 12)
            call check_case(executable, "one", &
                "runtime error: Array size mismatch in subroutine 'one_assumed'. " // &
                "Tried to match size 1 of argument number 5, but expected size is 6", 13)
            call check_case(executable, "rank2", &
                "runtime error: Array size mismatch in subroutine 'rank2'. " // &
                "Tried to match size 1 of argument number 2, but expected size is 3", 14)
            call check_case(executable, "plain", &
                "runtime error: Array size mismatch in subroutine 'plain'. " // &
                "Tried to match size 1 of argument number 1, but expected size is 6", 15)
        end if
    end if

contains

    subroutine run_matching()
        type(t) :: a, d
        complex :: x(3, 2), y(3), z(6)
        x = (1.0, 0.0)
        y = (1.0, 0.0)
        z = (1.0, 0.0)
        call s(a, 1, [1.0], [2.0], x, d)
        call explicit_shape(a, 1, [1.0], [2.0], x, d)
        call one_assumed(a, 1, [1.0], [2.0], x, d)
        call rank2(reshape([1.0, 2.0, 3.0, 4.0], [2, 2]), y)
        call plain(z)
        if (any(x /= (0.0, 0.0))) error stop 21
        if (any(y /= (0.0, 0.0))) error stop 22
        if (any(z /= (0.0, 0.0))) error stop 23
    end subroutine run_matching

    subroutine run_mismatch(which)
        character(len=*), intent(in) :: which
        type(t) :: a, d
        complex, allocatable :: x(:, :), v(:)
        allocate(x(1, 1), v(1))
        if (which == "posted") then
            call s(a, 1, [1.0], [2.0], x, d)
        else if (which == "explicit") then
            call explicit_shape(a, 1, [1.0], [2.0], x, d)
        else if (which == "one") then
            call one_assumed(a, 1, [1.0], [2.0], x, d)
        else if (which == "rank2") then
            call rank2(reshape([1.0, 2.0, 3.0, 4.0], [2, 2]), v)
        else if (which == "plain") then
            call plain(v)
        else
            error stop 4
        end if
    end subroutine run_mismatch

    subroutine check_case(executable, arg, expected, code)
        character(len=*), intent(in) :: executable, arg, expected
        integer, intent(in) :: code
        character(len=4096) :: line
        character(len=128) :: out
        integer :: u, ios, exitcode
        logical :: found
        out = "array_size_mismatch_argnum_01_" // trim(arg) // ".txt"
        call execute_command_line('"' // trim(executable) // '" ' // trim(arg) // &
            ' > "' // trim(out) // '" 2>&1', exitstat=exitcode)
        if (exitcode == 0) error stop 1
        open(newunit=u, file=trim(out), status='old', action='read', iostat=ios)
        if (ios /= 0) error stop 2
        found = .false.
        do
            read(u, '(a)', iostat=ios) line
            if (ios /= 0) exit
            if (index(line, expected) > 0) found = .true.
        end do
        close(u, status='delete')
        if (.not. found) error stop code
    end subroutine check_case

end program array_size_mismatch_argnum_01
