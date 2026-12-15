! Defined unformatted input (read(unformatted)) with multiple child READ
! statements on a sequential unformatted record (including allocatable array
! and deferred-length character components, partial reads, nested DTIO, and
! stream access).
module dtio_read_04_mod
    implicit none

    type :: pair_t
        integer :: a = 0
        integer :: b = 0
    contains
        procedure :: read_pair
        generic :: read(unformatted) => read_pair
    end type pair_t

    type :: vec_t
        integer, allocatable :: v(:)
    contains
        procedure, private :: read_vec
        generic :: read(unformatted) => read_vec
    end type vec_t

    type :: str_t
        character(len=:), allocatable :: raw
    contains
        procedure :: write_str
        procedure :: read_str
        generic :: write(unformatted) => write_str
        generic :: read(unformatted) => read_str
    end type str_t

    type :: outer_t
        type(pair_t) :: inner
        integer :: tail = 0
    contains
        procedure :: read_outer
        generic :: read(unformatted) => read_outer
    end type outer_t

contains

    subroutine read_pair(x, unit, iostat, iomsg)
        class(pair_t), intent(inout) :: x
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        read(unit, iostat=iostat, iomsg=iomsg) x%a
        if (iostat /= 0) return
        if (x%a < 0) then
            iostat = 42
            return
        end if
        read(unit, iostat=iostat, iomsg=iomsg) x%b
    end subroutine read_pair

    subroutine read_vec(x, unit, iostat, iomsg)
        class(vec_t), intent(inout) :: x
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        integer :: n
        read(unit, iostat=iostat, iomsg=iomsg) n
        if (iostat /= 0) return
        if (allocated(x%v)) deallocate(x%v)
        allocate(x%v(n))
        read(unit, iostat=iostat, iomsg=iomsg) x%v
    end subroutine read_vec

    subroutine write_str(dtv, unit, iostat, iomsg)
        class(str_t), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        write(unit, iostat=iostat, iomsg=iomsg) len(dtv%raw)
        if (iostat /= 0) return
        write(unit, iostat=iostat, iomsg=iomsg) dtv%raw
    end subroutine write_str

    subroutine read_str(dtv, unit, iostat, iomsg)
        class(str_t), intent(inout) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        integer :: n
        read(unit, iostat=iostat, iomsg=iomsg) n
        if (iostat /= 0) return
        if (allocated(dtv%raw)) deallocate(dtv%raw)
        allocate(character(len=n) :: dtv%raw)
        read(unit, iostat=iostat, iomsg=iomsg) dtv%raw
    end subroutine read_str

    subroutine read_outer(x, unit, iostat, iomsg)
        class(outer_t), intent(inout) :: x
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        read(unit, iostat=iostat, iomsg=iomsg) x%inner
        if (iostat /= 0) return
        read(unit, iostat=iostat, iomsg=iomsg) x%tail
    end subroutine read_outer

end module dtio_read_04_mod

program dtio_read_04
    use dtio_read_04_mod
    implicit none
    type(pair_t) :: p1, p2
    type(vec_t) :: v1, v2, v3
    type(str_t) :: s_in, s_in2, s_out, s_out2
    type(outer_t) :: o
    integer :: u, ios, next_val, unit_calls

    ! 1. Two scalar child READs in one sequential unformatted record,
    !    plus partial record read advancing cleanly to the next record.
    open(newunit=u, form='unformatted', status='scratch')
    write(u) 10, 20, 999
    write(u) 30, 40
    rewind(u)
    read(u, iostat=ios) p1
    if (ios /= 0 .or. p1%a /= 10 .or. p1%b /= 20) error stop 1
    read(u, iostat=ios) p2
    if (ios /= 0 .or. p2%a /= 30 .or. p2%b /= 40) error stop 2
    ! Reading at EOF preserves nonzero iostat
    read(u, iostat=ios) p2
    if (ios >= 0) error stop 3
    close(u)

    ! 2. Allocatable integer array component (including 0-length array and next record)
    open(newunit=u, form='unformatted', status='scratch')
    write(u) 2, 3, 4
    write(u) 0
    write(u) 3, 7, 8, 9
    rewind(u)
    read(u) v1
    if (.not. allocated(v1%v)) error stop 4
    if (size(v1%v) /= 2 .or. any(v1%v /= [3, 4])) error stop 5
    read(u, iostat=ios) v2
    if (ios /= 0 .or. .not. allocated(v2%v) .or. size(v2%v) /= 0) error stop 6
    read(u, iostat=ios) v3
    if (ios /= 0 .or. .not. allocated(v3%v)) error stop 7
    if (size(v3%v) /= 3 .or. any(v3%v /= [7, 8, 9])) error stop 8
    close(u)

    ! 3. Deferred-length allocatable character component: multi-record sequential & stream
    !    with multiple child WRITEs and multiple child READs
    s_in%raw = 'hello'
    s_in2%raw = 'world!'
    open(newunit=u, form='unformatted', status='scratch')
    write(u) s_in
    write(u) s_in2
    rewind(u)
    read(u, iostat=ios) s_out
    if (ios /= 0 .or. .not. allocated(s_out%raw)) error stop 9
    if (s_out%raw /= 'hello') error stop 10
    read(u, iostat=ios) s_out2
    close(u)
    if (ios /= 0 .or. .not. allocated(s_out2%raw)) error stop 11
    if (s_out2%raw /= 'world!') error stop 12

    deallocate(s_out%raw)
    deallocate(s_out2%raw)
    open(newunit=u, form='unformatted', access='stream', status='scratch')
    write(u) s_in
    write(u) s_in2
    rewind(u)
    read(u, iostat=ios) s_out
    if (ios /= 0 .or. .not. allocated(s_out%raw)) error stop 13
    if (s_out%raw /= 'hello') error stop 14
    read(u, iostat=ios) s_out2
    close(u)
    if (ios /= 0 .or. .not. allocated(s_out2%raw)) error stop 15
    if (s_out2%raw /= 'world!') error stop 16

    ! 4. Nested defined READ(unformatted) sharing one sequential record
    open(newunit=u, form='unformatted', status='scratch')
    write(u) 11, 22, 33
    write(u) 77
    rewind(u)
    read(u, iostat=ios) o
    if (ios /= 0 .or. o%inner%a /= 11 .or. o%inner%b /= 22 .or. o%tail /= 33) error stop 17
    read(u, iostat=ios) next_val
    if (ios /= 0 .or. next_val /= 77) error stop 18
    close(u)

    ! 5. Mid-record DTIO failure (user-defined error after opening a record)
    !    must drain the remainder of Record 1 and reset record state so the
    !    following READ advances cleanly to Record 2 without rewind.
    open(newunit=u, form='unformatted', status='scratch')
    write(u) -5, 20
    write(u) 30, 40
    rewind(u)
    p1%a = 0
    p1%b = 0
    read(u, iostat=ios) p1
    if (ios /= 42 .or. p1%a /= -5) error stop 19
    p2%a = 0
    p2%b = 0
    read(u, iostat=ios) p2
    if (ios /= 0 .or. p2%a /= 30 .or. p2%b /= 40) error stop 20
    close(u)

    ! Short-record child READ failure returns nonzero iostat
    open(newunit=u, form='unformatted', status='scratch')
    write(u) 10
    rewind(u)
    read(u, iostat=ios) p1
    if (ios == 0) error stop 22
    close(u)

    ! 6. Side-effecting unit expression must be evaluated exactly once
    open(newunit=u, form='unformatted', status='scratch')
    write(u) 55, 66
    rewind(u)
    unit_calls = 0
    read(get_unit(u, unit_calls), iostat=ios) p1
    if (ios /= 0 .or. p1%a /= 55 .or. p1%b /= 66 .or. unit_calls /= 1) error stop 21
    close(u)

    print *, 'ok'
contains

    integer function get_unit(u_in, calls)
        integer, intent(in) :: u_in
        integer, intent(inout) :: calls
        calls = calls + 1
        get_unit = u_in
    end function get_unit

end program dtio_read_04
