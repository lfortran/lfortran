! DTIO write in a parent module and its submodule, compiled before the main
! program (#14167).
module submodule_70_m
    implicit none
    type :: t
        integer :: x
    contains
        procedure :: write_t
        generic :: write(formatted) => write_t
    end type
    interface
        module subroutine do_write_sub(a, buf)
            type(t), intent(in) :: a
            character(len=*), intent(out) :: buf
        end subroutine
    end interface
contains
    subroutine write_t(dtv, unit, iotype, v_list, iostat, iomsg)
        class(t), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write(unit, "(I0)", iostat=iostat, iomsg=iomsg) dtv%x
    end subroutine

    subroutine do_write_parent(a, buf)
        type(t), intent(in) :: a
        character(len=*), intent(out) :: buf
        write(buf, "(DT)") a
    end subroutine
end module
