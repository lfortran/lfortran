! An access-stmt that makes several defined-io-generic-specs public at once:
! write(formatted), write(unformatted) and read(formatted) are distinct
! generic-specs, each given its access-spec once (C815)
module dtio_write_19_mod
    implicit none
    private
    public :: pair, write(formatted), write(unformatted)
    public :: read(formatted)

    type :: pair
        integer :: a = 0
        integer :: b = 0
    end type pair

    interface write(formatted)
        module procedure :: write_pair
    end interface

    interface write(unformatted)
        module procedure :: write_pair_unf
    end interface

    interface read(formatted)
        module procedure :: read_pair
    end interface

contains

    subroutine write_pair(dtv, unit, iotype, v_list, iostat, iomsg)
        class(pair), intent(in) :: dtv
        integer, intent(in) :: unit
        character(len=*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        if (iotype /= "LISTDIRECTED") error stop 10
        if (size(v_list) /= 0) error stop 11
        write(unit, '(i0, 1x, i0)', iostat=iostat, iomsg=iomsg) dtv%a, dtv%b
    end subroutine write_pair

    subroutine write_pair_unf(dtv, unit, iostat, iomsg)
        class(pair), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        write(unit, iostat=iostat, iomsg=iomsg) dtv%a, dtv%b
    end subroutine write_pair_unf

    subroutine read_pair(dtv, unit, iotype, v_list, iostat, iomsg)
        class(pair), intent(inout) :: dtv
        integer, intent(in) :: unit
        character(len=*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        if (iotype /= "LISTDIRECTED") error stop 12
        if (size(v_list) /= 0) error stop 13
        read(unit, *, iostat=iostat, iomsg=iomsg) dtv%a, dtv%b
    end subroutine read_pair

end module dtio_write_19_mod

program dtio_write_19
    use dtio_write_19_mod
    implicit none
    type(pair) :: p, q
    integer :: io
    character(len=40) :: line
    character(len=20) :: buf

    p%a = 12
    p%b = 34
    open(newunit=io, form="formatted", status="scratch")
    write(io, *) p
    rewind(io)
    read(io, '(a)') line
    close(io)
    print *, trim(adjustl(line))
    if (trim(adjustl(line)) /= "12 34") error stop 1

    buf = "56 78"
    read(buf, *) q
    if (q%a /= 56) error stop 2
    if (q%b /= 78) error stop 3
    print *, "ok"
end program dtio_write_19
