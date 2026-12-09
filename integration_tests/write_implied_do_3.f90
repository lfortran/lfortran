module write_implied_do_3_mod
    implicit none

    type t1_t
        integer :: val
    end type

    type t2_t
        type(t1_t) :: this
    end type

    type pair_t
        integer :: a
        real :: b
    end type

    type dtio_t
        integer :: v
    contains
        procedure :: wf
        generic :: write(formatted) => wf
    end type

contains

    subroutine wf(dtv, unit, iotype, v_list, iostat, iomsg)
        class(dtio_t), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write(unit, '("D",i0)', iostat=iostat) dtv%v
    end subroutine

    subroutine printout(t2, u)
        type(t2_t), intent(in) :: t2(:)
        integer, intent(in) :: u
        integer :: i

        print '(i0,a,z16)', (i, ': z', t2(i)%this, i=1, size(t2))
        write(u, '(i0,a,z16)') (i, ': z', t2(i)%this, i=1, size(t2))
    end subroutine

end module

program write_implied_do_3
    use write_implied_do_3_mod, only: t2_t, pair_t, dtio_t, printout
    implicit none

    type(t2_t) :: t2(4)
    type(pair_t) :: p(3)
    type(dtio_t) :: d(3)
    integer :: i, j, n, m, step, u, ios, vals(6)
    character(120) :: line

    t2%this%val = [(i * 16, i = 1, size(t2))]
    p = [pair_t(10, 1.5), pair_t(20, 2.5), pair_t(30, 3.5)]
    d = [dtio_t(7), dtio_t(8), dtio_t(9)]

    open(newunit=u, status='scratch', action='readwrite')
    call printout(t2, u)
    rewind(u)
    read(u, '(a)') line
    if (trim(line) /= '1: z              10') error stop 1
    read(u, '(a)') line
    if (trim(line) /= '2: z              20') error stop 2
    read(u, '(a)') line
    if (trim(line) /= '3: z              30') error stop 3
    read(u, '(a)') line
    if (trim(line) /= '4: z              40') error stop 4
    read(u, '(a)', iostat=ios) line
    if (ios >= 0) error stop 5
    close(u)

    ! List-directed output with runtime bound and step, and derived type
    n = 3
    step = 2
    print *, (i, t2(i)%this, i = 1, n)
    open(newunit=u, status='scratch', action='readwrite')
    write(u, *) (i, t2(i)%this, i = 1, n)
    write(u, *) (i, t2(i)%this, i = 1, n, step)
    rewind(u)
    read(u, '(a)') line
    read(line, *, iostat=ios) vals
    if (ios /= 0) error stop 6
    if (any(vals /= [1, 16, 2, 32, 3, 48])) error stop 7
    read(u, '(a)') line
    read(line, *, iostat=ios) vals(1:4)
    if (ios /= 0) error stop 8
    if (any(vals(1:4) /= [1, 16, 3, 48])) error stop 9
    close(u)

    ! Internal file write with mixed intrinsic and two different derived types
    n = 2
    write(line, '(*(i0,1x,i0,1x,i0,1x,f3.1,1x))') (i, t2(i)%this, p(i), i = 1, n)
    if (trim(line) /= '1 16 10 1.5 2 32 20 2.5') error stop 10

    ! Nested implied-do loop with runtime bounds
    n = 2
    m = 2
    write(line, '(*(i0,1x,i0,1x))') ((i, t2(i)%this, i = 1, n), j = 1, m)
    if (trim(line) /= '1 16 2 32 1 16 2 32') error stop 11

    ! Defined output (DTIO) in a runtime-bounded mixed-type implied-do loop
    n = 3
    write(line, '(*(i0,":",dt,1x))') (i, d(i), i = 1, n)
    if (trim(line) /= '1:D7 2:D8 3:D9') error stop 12
end program
