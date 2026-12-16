! Verify that defined unformatted I/O short-circuits subsequent DTIO items
! when an earlier DTIO procedure returns a nonzero iostat (F2023 12.6.4.8.3).
! Not labeled gfortran because gfortran 15.3 continues invoking subsequent
! DTIO procedures after a nonzero iostat.
module dtio_unformatted_02_mod
    implicit none

    type :: item_t
        integer :: v = -1
    contains
        procedure :: wu, ru
        generic :: write(unformatted) => wu
        generic :: read(unformatted) => ru
    end type

    integer :: wu_calls = 0
    integer :: ru_calls = 0

contains

    subroutine wu(dtv, unit, iostat, iomsg)
        class(item_t), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        wu_calls = wu_calls + 1
        if (dtv%v < 0) then
            iostat = 42
            iomsg = "negative value"
            return
        end if
        write(unit, iostat=iostat, iomsg=iomsg) dtv%v
    end subroutine

    subroutine ru(dtv, unit, iostat, iomsg)
        class(item_t), intent(inout) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        ru_calls = ru_calls + 1
        read(unit, iostat=iostat, iomsg=iomsg) dtv%v
    end subroutine

end module

program dtio_unformatted_02
    use dtio_unformatted_02_mod
    implicit none

    type(item_t) :: a, b, c, d
    integer :: u, ios

    ! 1. EOF on first DTIO item short-circuits the second DTIO item
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    c%v = -1; d%v = -1
    ru_calls = 0
    read(u, iostat=ios) c, d
    close(u)
    if (ios >= 0 .or. c%v /= -1 .or. d%v /= -1 .or. ru_calls /= 1) error stop 1

    ! 2. Positive iostat from first DTIO write short-circuits the second item
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    a%v = -5; b%v = 10
    wu_calls = 0
    write(u, iostat=ios) a, b
    close(u)
    if (ios /= 42 .or. wu_calls /= 1) error stop 2

    print *, "ok"
end program
