! A scalar pointer or allocatable integer, also as a component, as the unit of
! every input/output statement and as NEWUNIT=, REC= and POS=.
module file_unit_component_01_mod
    use iso_fortran_env, only: int64
    implicit none
    type :: stream_t
        integer, pointer :: p => null()
        integer, allocatable :: a
        integer(int64), allocatable :: pos
        integer, pointer :: rec => null()
    contains
        procedure :: finish
    end type
contains
    subroutine finish(self)
        class(stream_t), intent(inout) :: self
        close(self%p)
        deallocate(self%p)
    end subroutine
end module

program file_unit_component_01
    use file_unit_component_01_mod
    implicit none
    type(stream_t) :: s
    integer, allocatable :: u
    integer :: i, n
    logical :: is_open
    character(4) :: c
    namelist /numbers/ i

    ! Allocatable component
    allocate(s%a)
    open(newunit=s%a, status="scratch", form="formatted")
    if (s%a == 0) error stop 1
    write(s%a, "(i3)") 12
    write(s%a, *) 34
    flush(s%a)
    rewind(s%a)
    read(s%a, "(i3)") n
    if (n /= 12) error stop 2
    read(s%a, *) n
    if (n /= 34) error stop 3
    backspace(s%a)
    read(s%a, *) n
    if (n /= 34) error stop 4
    rewind(unit=s%a)
    write(unit=s%a, fmt="(i3)") 78
    rewind(unit=s%a)
    read(unit=s%a, fmt=*) n
    if (n /= 78) error stop 14
    rewind(s%a)
    i = 56
    write(s%a, nml=numbers)
    endfile(s%a)
    rewind(s%a)
    i = 0
    read(s%a, nml=numbers)
    if (i /= 56) error stop 5
    inquire(s%a, opened=is_open)
    if (.not. is_open) error stop 6
    close(s%a)
    inquire(unit=s%a, opened=is_open)
    if (is_open) error stop 7

    ! Pointer component
    allocate(s%p)
    open(newunit=s%p, status="scratch", form="unformatted")
    write(s%p) 5, 6
    rewind(s%p)
    read(s%p) i, n
    if (i /= 5 .or. n /= 6) error stop 8
    i = s%p
    call s%finish()
    inquire(unit=i, opened=is_open)
    if (is_open) error stop 9

    ! Allocatable variable
    allocate(u)
    open(newunit=u, status="scratch", form="formatted")
    write(u, "(a)") "text"
    rewind(u)
    read(u, "(a)") c
    if (c /= "text") error stop 10
    close(unit=u)
    u = 37
    open(unit=u, status="scratch", access="direct", recl=4, form="formatted")
    allocate(s%rec)
    s%rec = 2
    write(u, "(a)", rec=1) "abcd"
    write(u, "(a)", rec=s%rec) "efgh"
    read(u, "(a)", rec=s%rec) c
    if (c /= "efgh") error stop 11
    s%rec = 1
    read(u, "(a)", rec=s%rec) c
    if (c /= "abcd") error stop 12
    deallocate(s%rec)
    close(37)

    allocate(s%pos)
    open(unit=u, status="scratch", access="stream", form="unformatted")
    write(u) "abcdefgh"
    s%pos = 3
    write(u, pos=s%pos) "X"
    s%pos = 2
    read(u, pos=s%pos) c
    if (c /= "bXde") error stop 13
    close(u)
    print *, "ok"
end program
