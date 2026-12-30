! A namelist object that has the name of an external function of the file and
! gets its array bounds after the NAMELIST statement (#21805)

integer function level(k)
    integer :: k
    level = 10*k
end function

subroutine by_dimension(n)
    character(len=20) :: line
    namelist /input/ level
    dimension level(2)
    line = "&input level=5,6 /"
    read(line, nml=input)
    n = level(1) + 10*level(2)
end subroutine

subroutine by_attribute(n)
    character(len=20) :: line
    namelist /input/ level
    integer, dimension(2) :: level
    line = "&input level=7,8 /"
    read(line, nml=input)
    n = level(1) + 10*level(2)
end subroutine

subroutine by_type(n)
    character(len=20) :: line
    namelist /input/ level
    integer :: level(2)
    line = "&input level=3,4 /"
    read(line, nml=input)
    n = level(1) + 10*level(2)
end subroutine

subroutine by_common(n)
    character(len=20) :: line
    namelist /input/ level
    common /levels/ level(2)
    line = "&input level=1,2 /"
    read(line, nml=input)
    n = level(1) + 10*level(2)
end subroutine

program namelist_external_name_01
    implicit none
    integer :: n
    integer, external :: level
    call by_dimension(n)
    if (n /= 65) error stop 1
    call by_attribute(n)
    if (n /= 87) error stop 2
    call by_type(n)
    if (n /= 43) error stop 3
    call by_common(n)
    if (n /= 21) error stop 4
    if (level(3) /= 30) error stop 5
end program
