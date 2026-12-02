! Defined input (read(formatted)) from an internal file: the child READ in
! the procedure reads from the records of the parent's internal file
module dtio_read_01_mod
implicit none
type :: v
    integer :: a(3)
end type
interface read(formatted)
    module procedure rd
end interface
contains
subroutine rd(dtv, unit, iotype, v_list, iostat, iomsg)
    class(v), intent(inout) :: dtv
    integer, intent(in) :: unit
    character(*), intent(in) :: iotype
    integer, intent(in) :: v_list(:)
    integer, intent(out) :: iostat
    character(*), intent(inout) :: iomsg
    character(len=20) :: fmt
    if (iotype == "LISTDIRECTED") then
        if (size(v_list) /= 0) error stop 20
        read(unit, *, iostat=iostat, iomsg=iomsg) dtv%a
    else if (iotype == "DT") then
        if (size(v_list) /= 1) error stop 21
        write(fmt, '("(3I", I0, ")")') v_list(1)
        read(unit, fmt, iostat=iostat, iomsg=iomsg) dtv%a
    else if (iotype == "DTskip") then
        ! Skips v_list(1) characters, then reads integers of width v_list(2)
        if (size(v_list) /= 2) error stop 22
        write(fmt, '("(", I0, "X, 3I", I0, ")")') v_list(1), v_list(2)
        read(unit, fmt, iostat=iostat, iomsg=iomsg) dtv%a
    else
        error stop 23
    end if
end subroutine
end module

program dtio_read_01
use dtio_read_01_mod
implicit none
type(v) :: x, y
character(len=20) :: buf
character(len=8) :: recs(2)
integer :: ios

buf = "  1  2  3"
read(buf, '(DT(3))') x
if (any(x%a /= [1, 2, 3])) error stop 1

buf = " 10 20 30 40"
read(buf, '(DT(3))', iostat=ios) x
if (ios /= 0) error stop 2
if (any(x%a /= [10, 20, 30])) error stop 3

buf = "xx 4 5 6"
read(buf, "(DT'skip'(2, 2))") x
if (any(x%a /= [4, 5, 6])) error stop 4

buf = "4 5 6"
read(buf, *) y
if (any(y%a /= [4, 5, 6])) error stop 5

buf = "7, 8"
read(buf, *, iostat=ios) y
if (ios == 0) error stop 6

recs(1) = "11 12 13"
recs(2) = "14 15"
read(recs, *) y
if (any(y%a /= [11, 12, 13])) error stop 7
print *, "ok"
end program
