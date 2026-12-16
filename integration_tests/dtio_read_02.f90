! List-directed defined input (read(formatted)) skips leading blanks and
! blank records before invoking the defined input procedure (F2023 13.10.3.1),
! while explicit DT edit-descriptor input preserves leading blanks.
module dtio_read_02_mod
    implicit none
    type :: string_type
        sequence
        character(len=:), allocatable :: raw
    end type
    type :: int_type
        sequence
        integer :: val
    end type
    interface write(formatted)
        module procedure write_formatted
    end interface
    interface read(formatted)
        module procedure read_formatted
        module procedure read_int
    end interface
    integer :: read_calls = 0
    integer :: unit_calls = 0
    integer :: saved_unit = -1
contains
    integer function get_unit()
        unit_calls = unit_calls + 1
        get_unit = saved_unit
    end function
    subroutine write_formatted(string, unit, iotype, v_list, iostat, iomsg)
        type(string_type), intent(in) :: string
        integer, intent(in) :: unit
        character(len=*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        select case(iotype)
        case("LISTDIRECTED")
            write(unit, '(a)', iostat=iostat, iomsg=iomsg) string%raw
        case default
            write(unit, '(a)', iostat=iostat, iomsg=iomsg) string%raw
        end select
    end subroutine

    subroutine read_formatted(string, unit, iotype, v_list, iostat, iomsg)
        type(string_type), intent(inout) :: string
        integer, intent(in) :: unit
        character(len=*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        character(len=512) :: buffer
        integer :: chunk
        read_calls = read_calls + 1
        chunk = 0
        read(unit, '(a)', iostat=iostat, iomsg=iomsg, size=chunk, advance='no') buffer
        if (iostat == -2) iostat = 0
        string%raw = buffer(:chunk)
    end subroutine

    subroutine read_int(x, unit, iotype, v_list, iostat, iomsg)
        type(int_type), intent(inout) :: x
        integer, intent(in) :: unit
        character(len=*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        read_calls = read_calls + 1
        read(unit, '(i2)', iostat=iostat, iomsg=iomsg) x%val
    end subroutine
end module

program dtio_read_02
    use dtio_read_02_mod
    implicit none
    type(string_type) :: s, s2
    type(int_type) :: n
    integer :: io, stat
    character(len=20) :: buf
    character(len=10) :: recs(2)
    logical :: hit_end, hit_err

    ! 1. List-directed roundtrip (leading blank emitted under --std=f23)
    s%raw = "Important saved value"
    open(newunit=io, form="formatted", status="scratch")
    write(io, *) s
    write(io, *)
    s%raw = ""
    rewind(io)
    read(io, *, iostat=stat) s
    close(io)
    if (stat /= 0) error stop 1
    if (len(s%raw) /= 21) error stop 2
    if (s%raw /= "Important saved value") error stop 3

    ! 2. Explicit leading spaces in file (list-directed)
    open(newunit=io, form="formatted", status="scratch")
    write(io, '(a)') "   Important saved value"
    rewind(io)
    read(io, *, iostat=stat) s
    close(io)
    if (stat /= 0) error stop 4
    if (len(s%raw) /= 21) error stop 5
    if (s%raw /= "Important saved value") error stop 6

    ! 3. Explicit DT format must NOT skip leading blanks
    open(newunit=io, form="formatted", status="scratch")
    write(io, '(a)') "   Keep spaces"
    rewind(io)
    read(io, '(dt)', iostat=stat) s
    close(io)
    if (stat /= 0) error stop 7
    if (len(s%raw) /= 14) error stop 8
    if (s%raw /= "   Keep spaces") error stop 9

    ! 4. Blank line and leading tab/spaces before value (list-directed)
    open(newunit=io, form="formatted", status="scratch")
    write(io, '(a)') "   "
    write(io, '(a)') char(9) // "  Second line"
    rewind(io)
    read(io, *, iostat=stat) s
    close(io)
    if (stat /= 0) error stop 10
    if (len(s%raw) /= 11) error stop 11
    if (s%raw /= "Second line") error stop 12

    ! 5. Two consecutive list-directed reads separated by a blank line
    open(newunit=io, form="formatted", status="scratch")
    write(io, '(a)') "  First"
    write(io, '(a)') "   "
    write(io, '(a)') "   Second"
    rewind(io)
    read(io, *, iostat=stat) s
    if (stat /= 0 .or. s%raw /= "First") error stop 13
    read(io, *, iostat=stat) s2
    close(io)
    if (stat /= 0 .or. s2%raw /= "Second") error stop 14

    ! 6. Only spaces then EOF: iostat < 0 and read_formatted is not called
    read_calls = 0
    s%raw = "unchanged"
    open(newunit=io, form="formatted", status="scratch")
    write(io, '(a)') "   "
    rewind(io)
    read(io, *, iostat=stat) s
    close(io)
    if (stat >= 0) error stop 15
    if (read_calls /= 0) error stop 16
    if (s%raw /= "unchanged") error stop 17

    ! 7. Empty file with END= label
    read_calls = 0
    hit_end = .false.
    open(newunit=io, form="formatted", status="scratch")
    read(io, *, end=100) s
    error stop 18
100 hit_end = .true.
    close(io)
    if (.not. hit_end .or. read_calls /= 0) error stop 19

    ! 8. Internal file: list-directed skips blank records and leading blanks, DT keeps them
    buf = "   42"
    n%val = -1
    read(buf, '(dt)', iostat=stat) n
    if (stat /= 0 .or. n%val /= 0) error stop 20

    recs(1) = "   "
    recs(2) = "  42"
    n%val = -1
    read(recs, *, iostat=stat) n
    if (stat /= 0 .or. n%val /= 42) error stop 21

    ! 9. Blank-only internal file returns EOF without calling read_int
    read_calls = 0
    recs(1) = "   "
    recs(2) = "   "
    n%val = 99
    read(recs, *, iostat=stat) n
    if (stat >= 0 .or. read_calls /= 0 .or. n%val /= 99) error stop 22

    ! 10. Non-trivial unit expression is evaluated only once
    unit_calls = 0
    open(newunit=io, form="formatted", status="scratch")
    write(io, '(a)') "   From func unit"
    rewind(io)
    saved_unit = io
    s%raw = ""
    read(get_unit(), *, iostat=stat) s
    close(io)
    if (stat /= 0 .or. unit_calls /= 1 .or. s%raw /= "From func unit") error stop 23

    ! 11. ERR= on write-only unit (cannot read)
    read_calls = 0
    hit_err = .false.
    open(newunit=io, form="formatted", status="scratch", action="write")
    read(io, *, err=200) s
    error stop 24
200 hit_err = .true.
    close(io)
    if (.not. hit_err .or. read_calls /= 0) error stop 25

    print *, "ok"
end program
