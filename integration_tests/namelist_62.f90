! Test PUBLIC and PRIVATE accessibility for namelist groups in modules:
! - explicit PRIVATE before and after NAMELIST
! - default PRIVATE before and after NAMELIST
! - explicit PUBLIC before and after NAMELIST in a PRIVATE module
! - re-exporting a USE-associated namelist as PRIVATE
module namelist_61_m1
    implicit none
    integer :: x1 = 0, x2 = 0
    private :: nml_before
    namelist /nml_before/ x1
    namelist /nml_after/ x2
    private :: nml_after
contains
    subroutine read_m1()
        character(len=64) :: s
        s = "&nml_before x1=11 /"
        read(s, nml=nml_before)
        s = "&nml_after x2=22 /"
        read(s, nml=nml_after)
    end subroutine
end module

module namelist_61_m2
    implicit none
    integer, public :: x3 = 0, x4 = 0, x5 = 0
    namelist /nml_dflt_priv/ x3
    private
    public :: nml_pub_before
    namelist /nml_pub_before/ x4
    namelist /nml_pub_after/ x5
    public :: nml_pub_after
    public :: read_m2
contains
    subroutine read_m2()
        character(len=64) :: s
        s = "&nml_dflt_priv x3=33 /"
        read(s, nml=nml_dflt_priv)
    end subroutine
end module

module namelist_61_m3
    use namelist_61_m1
    use namelist_61_m2
    implicit none
    integer :: y1 = 0, y2 = 0, y3 = 0
    ! Same names as private namelists in m1 and m2 must not clash
    namelist /nml_before/ y1
    namelist /nml_after/ y2
    namelist /nml_dflt_priv/ y3
    ! Hide use-associated public namelist from further re-export
    private :: nml_pub_before
end module

program namelist_61
    use namelist_61_m1, only: x1, x2, read_m1
    use namelist_61_m2, only: x3, x4, x5, nml_pub_before, nml_pub_after, read_m2
    use namelist_61_m3, only: y1, y2, y3, nml_before, nml_after, nml_dflt_priv
    implicit none
    character(len=64) :: s

    call read_m1()
    if (x1 /= 11) error stop 1
    if (x2 /= 22) error stop 2

    call read_m2()
    if (x3 /= 33) error stop 3

    s = "&nml_pub_before x4=44 /"
    read(s, nml=nml_pub_before)
    if (x4 /= 44) error stop 4

    s = "&nml_pub_after x5=55 /"
    read(s, nml=nml_pub_after)
    if (x5 /= 55) error stop 5

    s = "&nml_before y1=101 /"
    read(s, nml=nml_before)
    if (y1 /= 101) error stop 6

    s = "&nml_after y2=102 /"
    read(s, nml=nml_after)
    if (y2 /= 102) error stop 7

    s = "&nml_dflt_priv y3=103 /"
    read(s, nml=nml_dflt_priv)
    if (y3 /= 103) error stop 8

    print *, "OK"
end program
