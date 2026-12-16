module template_dtio_01_m
    implicit none

    type :: Box
        integer :: val
    contains
        procedure :: write_fmt
        generic :: write(formatted) => write_fmt
    end type Box

    template dtio_tmpl {T}
        deferred type :: T
    contains
        subroutine format_box(b, marker, out)
            type(Box), intent(in) :: b
            type(T), intent(in) :: marker
            character(len=20), intent(out) :: out
            write(out, *) b
        end subroutine
    end template

contains

    subroutine write_fmt(dtv, unit, iotype, v_list, iostat, iomsg)
        class(Box), intent(in) :: dtv
        integer, intent(in) :: unit
        character(len=*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        write(unit, '(I0)', iostat=iostat, iomsg=iomsg) dtv%val
    end subroutine write_fmt

end module template_dtio_01_m

program template_dtio_01
    use template_dtio_01_m
    implicit none
    instantiate dtio_tmpl {integer}, only: format_box_i => format_box
    type(Box) :: b
    character(len=20) :: s

    b%val = 42
    call format_box_i(b, 0, s)
    if (trim(adjustl(s)) /= "42") error stop 1
end program template_dtio_01
