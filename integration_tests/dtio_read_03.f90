! DTIO read and write statements with non-default integer kind iostat=
! (int8, int16, int64): formatted (list-directed and explicit DT), internal
! file, unformatted, and end=/err= label branches.
module dtio_read_03_mod
    implicit none
    type :: item_t
        sequence
        integer :: x = 0
    end type
    interface read(formatted)
        module procedure read_fmt
    end interface
    interface write(formatted)
        module procedure write_fmt
    end interface
    interface read(unformatted)
        module procedure read_unfmt
    end interface
    interface write(unformatted)
        module procedure write_unfmt
    end interface
contains
    subroutine read_fmt(dtv, unit, iotype, v_list, iostat, iomsg)
        type(item_t), intent(inout) :: dtv
        integer, intent(in) :: unit
        character(len=*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        if (iotype == "DTfail") then
            iostat = 7
            iomsg = "forced error"
            return
        end if
        if (iotype == "LISTDIRECTED") then
            read(unit, *, iostat=iostat, iomsg=iomsg) dtv%x
        else
            read(unit, '(i2)', iostat=iostat, iomsg=iomsg) dtv%x
        end if
    end subroutine

    subroutine write_fmt(dtv, unit, iotype, v_list, iostat, iomsg)
        type(item_t), intent(in) :: dtv
        integer, intent(in) :: unit
        character(len=*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        if (iotype == "DTfail") then
            iostat = 7
            iomsg = "forced write error"
            return
        end if
        write(unit, '(i0)', iostat=iostat, iomsg=iomsg) dtv%x
    end subroutine

    subroutine read_unfmt(dtv, unit, iostat, iomsg)
        type(item_t), intent(inout) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        read(unit, iostat=iostat, iomsg=iomsg) dtv%x
    end subroutine

    subroutine write_unfmt(dtv, unit, iostat, iomsg)
        type(item_t), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        write(unit, iostat=iostat, iomsg=iomsg) dtv%x
    end subroutine
end module

program dtio_read_03
    use dtio_read_03_mod
    use iso_fortran_env, only: int8, int16, int64, iostat_end
    implicit none
    type(item_t) :: a, b
    integer(int8) :: stat1
    integer(int16) :: stat2
    integer(int64) :: stat8
    integer :: io
    character(len=32) :: buf
    logical :: hit_end, hit_err

    ! 1. Formatted list-directed DTIO write and read with int64, int16, int8
    a%x = 42
    open(newunit=io, form="formatted", status="scratch")
    stat8 = -99
    write(io, *, iostat=stat8) a
    if (stat8 /= 0_int64) error stop 1
    stat1 = -99
    write(io, *, iostat=stat1) item_t(99)
    if (stat1 /= 0_int8) error stop 2
    rewind(io)

    b%x = 0
    stat8 = -99
    read(io, *, iostat=stat8) b
    if (stat8 /= 0_int64 .or. b%x /= 42) error stop 3

    b%x = 0
    stat1 = -99
    read(io, *, iostat=stat1) b
    if (stat1 /= 0_int8 .or. b%x /= 99) error stop 4

    ! EOF on list-directed DTIO read (via skip_blanks path) with int64
    stat8 = 0
    read(io, *, iostat=stat8) b
    if (stat8 /= int(iostat_end, int64)) error stop 5
    close(io)

    ! 1b. Explicit DT formatted DTIO write and read with int16, plus stdout
    !     write(*, *, iostat=stat8) and non-zero DTIO write iostat propagation
    stat8 = -99
    write(*, *, iostat=stat8) a
    if (stat8 /= 0_int64) error stop 23

    open(newunit=io, form="formatted", status="scratch")
    stat2 = -99
    write(io, '(dt)', iostat=stat2) item_t(17)
    if (stat2 /= 0_int16) error stop 6
    rewind(io)

    b%x = 0
    stat2 = -99
    read(io, '(dt)', iostat=stat2) b
    if (stat2 /= 0_int16 .or. b%x /= 17) error stop 7

    stat2 = 0
    write(io, '(dt"fail")', iostat=stat2) item_t(17)
    if (stat2 /= 7_int16) error stop 24
    close(io)

    ! 2. Internal file DTIO read with int64 iostat
    buf = "   123"
    b%x = 0
    stat8 = -99
    read(buf, *, iostat=stat8) b
    if (stat8 /= 0_int64 .or. b%x /= 123) error stop 8

    ! 3. Unformatted DTIO write and read with int64, int16, int8
    open(newunit=io, form="unformatted", status="scratch")
    stat8 = -99
    write(io, iostat=stat8) item_t(55)
    if (stat8 /= 0_int64) error stop 9
    rewind(io)
    b%x = 0
    stat8 = -99
    read(io, iostat=stat8) b
    if (stat8 /= 0_int64 .or. b%x /= 55) error stop 10
    close(io)

    open(newunit=io, form="unformatted", status="scratch")
    stat2 = -99
    write(io, iostat=stat2) item_t(66)
    if (stat2 /= 0_int16) error stop 11
    rewind(io)
    b%x = 0
    stat2 = -99
    read(io, iostat=stat2) b
    if (stat2 /= 0_int16 .or. b%x /= 66) error stop 12
    close(io)

    open(newunit=io, form="unformatted", status="scratch")
    stat1 = -99
    write(io, iostat=stat1) item_t(77)
    if (stat1 /= 0_int8) error stop 13
    rewind(io)
    b%x = 0
    stat1 = -99
    read(io, iostat=stat1) b
    if (stat1 /= 0_int8 .or. b%x /= 77) error stop 14
    close(io)

    ! EOF on unformatted DTIO read with int16
    open(newunit=io, form="unformatted", status="scratch")
    stat2 = 0
    read(io, iostat=stat2) b
    if (stat2 /= int(iostat_end, int16)) error stop 15
    close(io)

    ! 4. DTIO custom iostat error propagation and end=/err= label branches
    open(newunit=io, form="formatted", status="scratch")
    write(io, '(a)') "   "
    rewind(io)
    hit_end = .false.
    stat8 = 0
    read(io, *, iostat=stat8, end=100) b
    error stop 16
100 continue
    hit_end = .true.
    if (.not. hit_end .or. stat8 /= int(iostat_end, int64)) error stop 17

    rewind(io)
    stat2 = 0
    read(io, '(dt"fail")', iostat=stat2) b
    if (stat2 /= 7_int16) error stop 18
    close(io)

    open(newunit=io, form="formatted", status="scratch", action="write")
    hit_err = .false.
    stat2 = 0
    read(io, *, iostat=stat2, err=200) b
    error stop 19
200 continue
    hit_err = .true.
    if (.not. hit_err .or. stat2 <= 0_int16) error stop 20
    close(io)

    open(newunit=io, form="unformatted", status="scratch")
    hit_end = .false.
    stat1 = 0
    read(io, iostat=stat1, end=300) b
    error stop 21
300 continue
    hit_end = .true.
    if (.not. hit_end .or. stat1 /= int(iostat_end, int8)) error stop 22
    close(io)

    print *, "ok"
end program
