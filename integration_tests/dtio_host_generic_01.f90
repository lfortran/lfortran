! The generic interface of the host for t1 is used where the scope has another
! one with the same generic specification, for t2
module dtio_host_generic_01_m1
implicit none
type :: t1
    integer :: i = 0
end type
interface write(formatted)
    module procedure write1
end interface
interface read(formatted)
    module procedure read1
end interface
contains
    subroutine write1(dtv, unit, iotype, vlist, iostat, iomsg)
        class(t1), intent(in) :: dtv
        integer, intent(in) :: unit, vlist(:)
        character(*), intent(in) :: iotype
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write(unit, '(a,i0)', iostat=iostat, iomsg=iomsg) 'A', dtv%i
    end subroutine

    subroutine read1(dtv, unit, iotype, vlist, iostat, iomsg)
        class(t1), intent(inout) :: dtv
        integer, intent(in) :: unit, vlist(:)
        character(*), intent(in) :: iotype
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        read(unit, *, iostat=iostat, iomsg=iomsg) dtv%i
        dtv%i = dtv%i + 100
    end subroutine
end module

module dtio_host_generic_01_m2
implicit none
type :: t2
    integer :: i = 0
end type
interface write(formatted)
    module procedure write2
end interface
interface read(formatted)
    module procedure read2
end interface
contains
    subroutine write2(dtv, unit, iotype, vlist, iostat, iomsg)
        class(t2), intent(in) :: dtv
        integer, intent(in) :: unit, vlist(:)
        character(*), intent(in) :: iotype
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write(unit, '(a,i0)', iostat=iostat, iomsg=iomsg) 'B', dtv%i
    end subroutine

    subroutine read2(dtv, unit, iotype, vlist, iostat, iomsg)
        class(t2), intent(inout) :: dtv
        integer, intent(in) :: unit, vlist(:)
        character(*), intent(in) :: iotype
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        read(unit, *, iostat=iostat, iomsg=iomsg) dtv%i
        dtv%i = dtv%i + 200
    end subroutine
end module

module dtio_host_generic_01_h
use dtio_host_generic_01_m1
implicit none
contains
    subroutine in_procedure()
        use dtio_host_generic_01_m2
        type(t1) :: x
        type(t2) :: y
        call check(x, y)
        call in_block(x)
    contains
        subroutine check(x, y)
            type(t1), intent(inout) :: x
            type(t2), intent(inout) :: y
            character(20) :: line
            line = '1'
            read(line, *) x
            line = '2'
            read(line, *) y
            if (x%i /= 101 .or. y%i /= 202) error stop 1
            write(line, '(dt,dt)') x, y
            if (line /= 'A101B202') error stop 2
        end subroutine
    end subroutine

    subroutine in_block(x)
        type(t1), intent(in) :: x
        character(20) :: line
        block
            use dtio_host_generic_01_m2
            type(t2) :: y
            y%i = 7
            write(line, '(dt,dt)') x, y
            if (line /= 'A101B7') error stop 3
        end block
    end subroutine
end module

program dtio_host_generic_01
use dtio_host_generic_01_h, only: in_procedure
implicit none
call in_procedure()
end program
