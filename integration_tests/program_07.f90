program program_07
    ! The name of the main program is not known in the external procedures of
    ! the same file, which can use it for an implicitly typed local variable.
    integer :: r
    external ten
    call s(r)
    if (r /= 5) error stop 1
    call t(r)
    if (r /= 6) error stop 2
    call u(r)
    if (r /= 7) error stop 3
    call v(r)
    if (r /= 8) error stop 4
    call w(r)
    if (r /= 9) error stop 5
    call x(ten, r)
    if (r /= 10) error stop 6
end program program_07

subroutine s(r)
    integer :: r
    program_07 = 4.5
    program_07 = max(program_07, 1.0) + 0.5
    r = int(program_07)
end subroutine s

subroutine t(r)
    implicit integer (p)
    dimension program_07(3)
    integer :: r
    do i = 1, 3
        program_07(i) = i
    end do
    r = sum(program_07)
end subroutine t

subroutine u(r)
    ! Statement function
    integer :: r
    program_07(x) = x + 5
    r = int(program_07(2.0))
end subroutine u

subroutine v(r)
    ! Namelist group object
    integer :: r
    character(len=40) :: line
    namelist /group/ program_07
    line = "&group program_07 = 8.0 /"
    read(line, nml=group)
    r = int(program_07)
end subroutine v

subroutine w(r)
    ! Assigned GO TO
    implicit integer (p)
    integer :: r
    r = 0
    assign 10 to program_07
    go to program_07
    r = 100
10  r = r + 9
end subroutine w

subroutine x(program_07, r)
    ! Dummy procedure
    integer :: r
    external program_07
    call program_07(r)
end subroutine x

subroutine ten(r)
    integer :: r
    r = 10
end subroutine ten
