! A defined input/output procedure of a generic interface that is not
! accessible is not used (F2023 12.6.4.8.2): the components are transferred
module dtio_not_accessible_01_m
implicit none
type :: t
    integer :: i = 0
end type
interface write(formatted)
    module procedure write_t
end interface
interface read(formatted)
    module procedure read_t
end interface
contains
    subroutine write_t(dtv, unit, iotype, vlist, iostat, iomsg)
        class(t), intent(in) :: dtv
        integer, intent(in) :: unit, vlist(:)
        character(*), intent(in) :: iotype
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write(unit, '(i4)', iostat=iostat, iomsg=iomsg) dtv%i + 100
    end subroutine

    subroutine read_t(dtv, unit, iotype, vlist, iostat, iomsg)
        class(t), intent(inout) :: dtv
        integer, intent(in) :: unit, vlist(:)
        character(*), intent(in) :: iotype
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        read(unit, *, iostat=iostat, iomsg=iomsg) dtv%i
        dtv%i = dtv%i + 1000
    end subroutine
end module

program dtio_not_accessible_01
use dtio_not_accessible_01_m, only: t
implicit none
type(t) :: a
character(20) :: line
integer :: i
a%i = 5
write(line, *) a
read(line, *) i
if (i /= 5) error stop
write(line, '(i3)') a
if (line /= '  5') error stop
line = '7'
read(line, *) a
if (a%i /= 7) error stop
end program
