program file_open_17
    ! OPEN on a read-only file:
    ! - ACTION='READ' (with STATUS='OLD' or 'UNKNOWN', sequential or stream) succeeds
    ! - Omitted ACTION= falls back to read-only (INQUIRE ACTION='READ', WRITE fails)
    ! - Explicit ACTION='READWRITE' or 'WRITE' fails with nonzero IOSTAT
    ! - STATUS='UNKNOWN', ACTION='READ' on a nonexistent file fails without creating it
    implicit none
    integer :: u, ios, estat, env_stat
    character(len=32) :: os_name, line, act
    character(len=5) :: raw
    logical :: is_windows, exists
    character(len=*), parameter :: filename = 'file_open_17_readonly.dat'
    character(len=*), parameter :: missing = 'file_open_17_missing.dat'

    call get_environment_variable('OS', os_name, status=env_stat)
    is_windows = (env_stat == 0 .and. trim(os_name) == 'Windows_NT')

    ! Create fixture file and make it read-only
    open(newunit=u, file=filename, status='replace', iostat=ios)
    if (ios /= 0) error stop 1
    write(u, '(a)') 'hello readonly'
    close(u)

    if (is_windows) then
        call execute_command_line('attrib +R ' // filename, exitstat=estat)
    else
        call execute_command_line('chmod 444 ' // filename, exitstat=estat)
    end if
    if (estat /= 0) then
        call cleanup()
        error stop 2
    end if

    ! Permission bits do not restrict root (e.g. in a container build), so
    ! the file may still be writable; then there is nothing to test.
    if (.not. is_windows) then
        call execute_command_line('test -w ' // filename, exitstat=estat)
        if (estat == 0) then
            call cleanup()
            print *, 'ok'
            stop
        end if
    end if

    ! 1. STATUS='OLD', ACTION='READ'
    open(newunit=u, file=filename, status='old', action='read', iostat=ios)
    if (ios /= 0) then
        call cleanup()
        error stop 3
    end if
    inquire(unit=u, action=act)
    if (trim(act) /= 'READ') then
        close(u)
        call cleanup()
        error stop 4
    end if
    read(u, '(a)', iostat=ios) line
    close(u)
    if (ios /= 0 .or. trim(line) /= 'hello readonly') then
        call cleanup()
        error stop 5
    end if

    ! 2. STATUS='OLD', omitted ACTION= (falls back to read-only)
    open(newunit=u, file=filename, status='old', iostat=ios)
    if (ios /= 0) then
        call cleanup()
        error stop 6
    end if
    inquire(unit=u, action=act)
    if (trim(act) /= 'READ') then
        close(u)
        call cleanup()
        error stop 7
    end if
    line = ''
    read(u, '(a)', iostat=ios) line
    if (ios /= 0 .or. trim(line) /= 'hello readonly') then
        close(u)
        call cleanup()
        error stop 8
    end if
    write(u, '(a)', iostat=ios) 'should fail'
    close(u)
    if (ios == 0) then
        call cleanup()
        error stop 9
    end if

    ! 3. STATUS='UNKNOWN', ACTION='READ' on existing read-only file
    open(newunit=u, file=filename, status='unknown', action='read', iostat=ios)
    if (ios /= 0) then
        call cleanup()
        error stop 10
    end if
    inquire(unit=u, action=act)
    close(u)
    if (trim(act) /= 'READ') then
        call cleanup()
        error stop 11
    end if

    ! 4. STATUS='UNKNOWN', omitted ACTION= on existing read-only file
    open(newunit=u, file=filename, status='unknown', iostat=ios)
    if (ios /= 0) then
        call cleanup()
        error stop 12
    end if
    inquire(unit=u, action=act)
    close(u)
    if (trim(act) /= 'READ') then
        call cleanup()
        error stop 13
    end if

    ! 5. STATUS='OLD', ACTION='READ', ACCESS='STREAM', FORM='UNFORMATTED'
    open(newunit=u, file=filename, status='old', action='read', &
        access='stream', form='unformatted', iostat=ios)
    if (ios /= 0) then
        call cleanup()
        error stop 14
    end if
    inquire(unit=u, action=act)
    if (trim(act) /= 'READ') then
        close(u)
        call cleanup()
        error stop 15
    end if
    read(u, iostat=ios) raw
    close(u)
    if (ios /= 0 .or. raw /= 'hello') then
        call cleanup()
        error stop 16
    end if

    ! 6. Explicit ACTION='READWRITE' on read-only file must fail
    open(newunit=u, file=filename, status='old', action='readwrite', iostat=ios)
    if (ios == 0) then
        close(u)
        call cleanup()
        error stop 17
    end if

    ! 7. Explicit ACTION='WRITE' on read-only file must fail
    open(newunit=u, file=filename, status='old', action='write', iostat=ios)
    if (ios == 0) then
        close(u)
        call cleanup()
        error stop 18
    end if

    ! 8. STATUS='UNKNOWN', explicit ACTION='READWRITE' on read-only file must fail
    open(newunit=u, file=filename, status='unknown', action='readwrite', iostat=ios)
    if (ios == 0) then
        close(u)
        call cleanup()
        error stop 19
    end if

    ! 9. STATUS='UNKNOWN', explicit ACTION='WRITE' on read-only file must fail
    open(newunit=u, file=filename, status='unknown', action='write', iostat=ios)
    if (ios == 0) then
        close(u)
        call cleanup()
        error stop 20
    end if

    ! 10. STATUS='UNKNOWN', ACTION='READ' on nonexistent file must fail without creating it
    open(newunit=u, file=missing, status='unknown', action='read', iostat=ios)
    if (ios == 0) then
        close(u, status='delete')
        call cleanup()
        error stop 21
    end if
    inquire(file=missing, exist=exists)
    if (exists) then
        open(newunit=u, file=missing, status='old', iostat=ios)
        if (ios == 0) close(u, status='delete')
        call cleanup()
        error stop 22
    end if

    call cleanup()
    print *, 'ok'

contains

    subroutine cleanup()
        integer :: cu, cios, cestat
        if (is_windows) then
            call execute_command_line('attrib -R ' // filename, exitstat=cestat)
        else
            call execute_command_line('chmod 644 ' // filename, exitstat=cestat)
        end if
        open(newunit=cu, file=filename, status='old', iostat=cios)
        if (cios == 0) close(cu, status='delete')
    end subroutine cleanup

end program file_open_17
