! A section of a type whose defined input procedure is not accessible here,
! with a bound that an earlier item reads: its components are read
module read_section_bounds_02_m
implicit none
type :: t
    integer :: i = 0
end type
interface read(unformatted)
    module procedure read_t
end interface
contains
    subroutine read_t(dtv, unit, iostat, iomsg)
        class(t), intent(inout) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        read(unit, iostat=iostat, iomsg=iomsg) dtv%i
        dtv%i = dtv%i + 100
    end subroutine
end module

program read_section_bounds_02
use read_section_bounds_02_m, only: t
implicit none
type(t) :: a(3)
integer :: u, n
open(newunit=u, status="scratch", form="unformatted")
write(u) 2, 5, 6
rewind(u)
n = 1
read(u) n, a(1:n)
if (n /= 2 .or. any(a%i /= [5, 6, 0])) error stop
close(u)
end program
