module dtio_write_20_mod
    implicit none
    type :: t
        integer :: v = -1
    contains
        procedure :: wu
        procedure :: add_i
        generic :: write(unformatted) => wu
        generic :: operator(+) => add_i
    end type

    type :: t2
        integer :: v = -1
    end type

    interface write(unformatted)
        module procedure wu2
    end interface

    integer :: calls = 0
    integer :: which = 0
    integer :: last_val = -1
contains
    subroutine wu(dtv, unit, iostat, iomsg)
        class(t), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        which = 1
        last_val = dtv%v
        write(unit, iostat=iostat, iomsg=iomsg) dtv%v
    end subroutine

    subroutine wu2(dtv, unit, iostat, iomsg)
        class(t2), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        which = 2
        last_val = dtv%v
        write(unit, iostat=iostat, iomsg=iomsg) dtv%v
    end subroutine

    type(t) function make_t(x)
        integer, intent(in) :: x
        calls = calls + 1
        make_t%v = x
    end function

    type(t2) function make_t2(x)
        integer, intent(in) :: x
        calls = calls + 1
        make_t2%v = x
    end function

    integer function add_i(this, k)
        class(t), intent(in) :: this
        integer, intent(in) :: k
        add_i = this%v + k
    end function

    integer function make_i(x)
        integer, intent(in) :: x
        calls = calls + 1
        make_i = x
    end function
end module

program dtio_write_20
    use dtio_write_20_mod
    implicit none
    integer :: u, val

    open(newunit=u, status="scratch", form="unformatted")

    ! Type-bound write(unformatted) with function-call item
    calls = 0
    which = 0
    last_val = -1
    write(u) make_t(42)
    if (calls /= 1) error stop 1
    if (which /= 1) error stop 2
    if (last_val /= 42) error stop 3
    rewind(u)
    read(u) val
    if (val /= 42) error stop 4

    ! Type-bound write(unformatted) with structure constructor item
    rewind(u)
    calls = 0
    which = 0
    last_val = -1
    write(u) t(make_i(7))
    if (calls /= 1) error stop 5
    if (which /= 1) error stop 6
    if (last_val /= 7) error stop 7
    rewind(u)
    read(u) val
    if (val /= 7) error stop 8

    ! Interface write(unformatted) with function-call item
    rewind(u)
    calls = 0
    which = 0
    last_val = -1
    write(u) make_t2(99)
    if (calls /= 1) error stop 9
    if (which /= 2) error stop 10
    if (last_val /= 99) error stop 11
    rewind(u)
    read(u) val
    if (val /= 99) error stop 12

    ! Interface write(unformatted) with structure constructor item
    rewind(u)
    calls = 0
    which = 0
    last_val = -1
    write(u) t2(make_i(13))
    if (calls /= 1) error stop 13
    if (which /= 2) error stop 14
    if (last_val /= 13) error stop 15
    rewind(u)
    read(u) val
    if (val /= 13) error stop 16

    ! Type-bound function call (operator) on a structure constructor
    calls = 0
    val = t(make_i(21)) + 1
    if (calls /= 1) error stop 17
    if (val /= 22) error stop 18

    close(u)
end program
