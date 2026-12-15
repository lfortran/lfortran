! Defined unformatted I/O (write(unformatted) and read(unformatted)) with
! multiple items in a single I/O list: stream and sequential access, mixed
! derived-type and intrinsic/plain-struct items, multiple derived types,
! iostat short-circuiting, non-default kind iostat, function-call items,
! and single evaluation of a non-trivial unit expression.
module dtio_unformatted_01_mod
    implicit none

    type :: item_t
        integer :: v = -1
    contains
        procedure :: wu, ru
        generic :: write(unformatted) => wu
        generic :: read(unformatted) => ru
    end type

    type :: pair_t
        integer :: a = -1
        integer :: b = -1
    end type

    type :: plain_t
        integer :: x = -1
        integer :: y = -1
    end type

    interface write(unformatted)
        module procedure write_pair
    end interface

    interface read(unformatted)
        module procedure read_pair
    end interface

    integer :: ru_calls = 0
    integer :: unit_calls = 0
    integer :: make_calls = 0
    integer :: saved_unit = -1

contains

    subroutine wu(dtv, unit, iostat, iomsg)
        class(item_t), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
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

    subroutine write_pair(dtv, unit, iostat, iomsg)
        class(pair_t), intent(in) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        write(unit, iostat=iostat, iomsg=iomsg) dtv%a, dtv%b
    end subroutine

    subroutine read_pair(dtv, unit, iostat, iomsg)
        class(pair_t), intent(inout) :: dtv
        integer, intent(in) :: unit
        integer, intent(out) :: iostat
        character(len=*), intent(inout) :: iomsg
        read(unit, iostat=iostat, iomsg=iomsg) dtv%a, dtv%b
    end subroutine

    integer function get_unit()
        unit_calls = unit_calls + 1
        get_unit = saved_unit
    end function

    type(item_t) function make_item(val)
        integer, intent(in) :: val
        make_calls = make_calls + 1
        make_item%v = val
    end function

end module

program dtio_unformatted_01
    use dtio_unformatted_01_mod
    use iso_fortran_env, only: int64
    implicit none

    type(item_t) :: a, b, e, c, d, f
    type(pair_t) :: p1, p2
    type(plain_t) :: pl1, pl2
    integer :: u, ios, n1, n2, m1, m2, r1, r2, r3, r4
    integer(int64) :: stat8

    a%v = 1
    b%v = 2
    e%v = 3

    ! 1. Stream access: multiple DTIO items in one WRITE and one READ
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    write(u) a, b
    rewind(u)
    c%v = -1; d%v = -1
    read(u, iostat=ios) c, d
    close(u)
    if (ios /= 0 .or. c%v /= 1 .or. d%v /= 2) error stop 1

    ! 2. Stream access: multi-item WRITE followed by separate single-item READs
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    write(u) a, b
    rewind(u)
    c%v = -1; d%v = -1
    read(u, iostat=ios) c
    if (ios /= 0 .or. c%v /= 1) error stop 2
    read(u, iostat=ios) d
    close(u)
    if (ios /= 0 .or. d%v /= 2) error stop 3

    ! 3. Sequential access: three DTIO items in one WRITE and one READ
    open(newunit=u, status='scratch', form='unformatted', access='sequential')
    write(u) a, b, e
    rewind(u)
    c%v = -1; d%v = -1; f%v = -1
    read(u, iostat=ios) c, d, f
    close(u)
    if (ios /= 0 .or. c%v /= 1 .or. d%v /= 2 .or. f%v /= 3) error stop 4

    ! 4. Mixed intrinsic + DTIO items (stream)
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    n1 = 10; n2 = 20
    write(u) n1, a, n2, b
    rewind(u)
    m1 = -1; m2 = -1; c%v = -1; d%v = -1
    read(u, iostat=ios) m1, c, m2, d
    close(u)
    if (ios /= 0 .or. m1 /= 10 .or. c%v /= 1 .or. m2 /= 20 .or. d%v /= 2) error stop 5

    ! 5. Mixed intrinsic + DTIO items (sequential)
    open(newunit=u, status='scratch', form='unformatted', access='sequential')
    write(u) n1, a, n2, b
    rewind(u)
    m1 = -1; m2 = -1; c%v = -1; d%v = -1
    read(u, iostat=ios) m1, c, m2, d
    close(u)
    if (ios /= 0 .or. m1 /= 10 .or. c%v /= 1 .or. m2 /= 20 .or. d%v /= 2) error stop 6

    ! 6. Mixed DTIO + plain derived type (no DTIO) + second DTIO type (interface block)
    p1 = pair_t(30, 40)
    pl1 = plain_t(50, 60)
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    write(u) a, pl1, p1
    rewind(u)
    c%v = -1; pl2 = plain_t(-1, -1); p2 = pair_t(-1, -1)
    read(u, iostat=ios) c, pl2, p2
    close(u)
    if (ios /= 0 .or. c%v /= 1 .or. pl2%x /= 50 .or. pl2%y /= 60 &
        .or. p2%a /= 30 .or. p2%b /= 40) error stop 7

    ! 7. EOF on empty file: returns negative iostat and leaves items unchanged
    !    (DTIO-to-DTIO short-circuiting ru_calls == 1 is verified in
    !    dtio_unformatted_02.f90 because gfortran 15.3 does not short-circuit
    !    subsequent DTIO items after a nonzero iostat.)
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    c%v = -1; d%v = -1
    read(u, iostat=ios) c, d
    close(u)
    if (ios >= 0 .or. c%v /= -1 .or. d%v /= -1) error stop 8

    ! 8. EOF on second item: first item succeeds, second hits EOF
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    write(u) a
    rewind(u)
    c%v = -1; d%v = -1
    ru_calls = 0
    read(u, iostat=ios) c, d
    close(u)
    if (ios >= 0 .or. c%v /= 1 .or. d%v /= -1 .or. ru_calls /= 2) error stop 9

    ! 9. Non-default integer kind iostat= with multiple items
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    stat8 = -99_int64
    write(u, iostat=stat8) a, b
    if (stat8 /= 0_int64) error stop 10
    rewind(u)
    c%v = -1; d%v = -1
    stat8 = -99_int64
    read(u, iostat=stat8) c, d
    close(u)
    if (stat8 /= 0_int64 .or. c%v /= 1 .or. d%v /= 2) error stop 11

    ! 10. Non-trivial unit expression evaluated once per statement
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    saved_unit = u
    unit_calls = 0
    write(get_unit()) a, b
    if (unit_calls /= 1) error stop 12
    rewind(u)
    unit_calls = 0
    c%v = -1; d%v = -1
    read(get_unit()) c, d
    close(u)
    if (unit_calls /= 1 .or. c%v /= 1 .or. d%v /= 2) error stop 13

    ! 11. Function-call items in multi-item DTIO write are evaluated once each
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    make_calls = 0
    write(u) make_item(100), make_item(200)
    if (make_calls /= 2) error stop 14
    rewind(u)
    c%v = -1; d%v = -1
    read(u) c, d
    close(u)
    if (c%v /= 100 .or. d%v /= 200) error stop 14

    ! 12. Mixed non-DTIO + DTIO EOF with iostat= and end= short-circuits DTIO
    open(newunit=u, status='scratch', form='unformatted', access='stream')
    m1 = -1; c%v = -1
    ru_calls = 0
    read(u, iostat=ios) m1, c
    if (ios >= 0 .or. m1 /= -1 .or. c%v /= -1 .or. ru_calls /= 0) error stop 15
    rewind(u)
    m1 = -1; c%v = -1
    ru_calls = 0
    read(u, end=100) m1, c
    error stop 16
100 continue
    close(u)
    if (m1 /= -1 .or. c%v /= -1 .or. ru_calls /= 0) error stop 17

    ! 13. Sequential unformatted single-record framing: mixed DTIO + non-DTIO
    !     WRITE produces one record readable by a single plain READ
    open(newunit=u, status='scratch', form='unformatted', access='sequential')
    n1 = 10; n2 = 20
    write(u) n1, a, n2, b
    rewind(u)
    r1 = -1; r2 = -1; r3 = -1; r4 = -1
    read(u, iostat=ios) r1, r2, r3, r4
    if (ios /= 0 .or. r1 /= 10 .or. r2 /= 1 .or. r3 /= 20 .or. r4 /= 2) error stop 18
    read(u, iostat=ios) r1
    close(u)
    if (ios >= 0) error stop 19

    ! 14. Sequential unformatted single-record framing: one plain record
    !     readable by a single mixed non-DTIO + DTIO READ
    open(newunit=u, status='scratch', form='unformatted', access='sequential')
    write(u) 11, 22, 33, 44
    rewind(u)
    m1 = -1; m2 = -1; c%v = -1; d%v = -1
    read(u, iostat=ios) m1, c, m2, d
    if (ios /= 0 .or. m1 /= 11 .or. c%v /= 22 .or. m2 /= 33 .or. d%v /= 44) error stop 20
    read(u, iostat=ios) r1
    close(u)
    if (ios >= 0) error stop 21

    ! 15. Sequential unformatted partial read skips remaining items in record 1
    !     and advances cleanly to record 2
    open(newunit=u, status='scratch', form='unformatted', access='sequential')
    write(u) a, b
    write(u) n1, e
    rewind(u)
    c%v = -1; m1 = -1; f%v = -1
    read(u, iostat=ios) c
    if (ios /= 0 .or. c%v /= 1) error stop 22
    read(u, iostat=ios) m1, f
    close(u)
    if (ios /= 0 .or. m1 /= 10 .or. f%v /= 3) error stop 23

    print *, "ok"
end program
