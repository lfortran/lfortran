! Semantic errors of coarray statements and intrinsics, compiled with --coarray=true
program continue_compilation_coarrays_semantics
    use iso_fortran_env, only: atomic_int_kind, event_type, lock_type, notify_type, team_type
    implicit none
    integer :: i[*], s, x, ia(2) = 1
    type(event_type) :: ev[*], e[*]
    type(notify_type) :: n[*], ns(2)[*]
    integer :: ia_arr(2)[*]
    type(team_type) :: t
    integer :: b[*]
    integer(atomic_int_kind) :: a[*], ca(3)[*], v
    integer(4) :: v4
    integer(8) :: s8
    logical(8) :: l[*]

    ! the event variable is not of type event_type
    event post(i)
    ! the event variable of event wait is coindexed
    event wait(ev[1])
    ! until_count appears twice, after another specifier
    event wait(ev, stat=s, until_count=1, until_count=2)

    ! the level of get_team is not an integer
    t = get_team(1.0)
    ! the level of get_team is an array
    t = get_team(ia)
    ! too many arguments
    t = get_team(1, 2)
    ! the result of get_team is a team_type
    x = get_team()

    ! atom is not integer(atomic_int_kind)
    call atomic_define(b[1], 1)
    ! atom without a coindex
    call atomic_define(a, 1_atomic_int_kind)
    ! atom is an array element
    call atomic_define(ca(2)[1], 1_atomic_int_kind)
    ! value of atomic_ref is not of kind atomic_int_kind
    call atomic_ref(v4, a[1])
    ! value is not an integer
    call atomic_define(a[1], 1.0)
    ! stat is not a default integer
    call atomic_define(a[1], 1, s8)
    ! wrong number of arguments
    call atomic_define(a[1])
    ! logical atom
    call atomic_define(l[1], .true.)

    ! the variable is an event_type
    notify wait(e)
    ! the variable of EVENT WAIT is a notify_type
    event wait(n)
    ! coindexed
    notify wait(n[1])
    ! not a scalar
    notify wait(ns)
    ! not a specifier of NOTIFY WAIT
    notify wait(n, count=1)
    ! until_count is not an integer
    notify wait(n, until_count=1.5)

    ! NOTIFY= is not in the image selector of the variable of an assignment
    x = i[1, notify=n]
    ! the variable of NOTIFY= is not of type notify_type
    i[1, notify=ev] = 1
    ! the variable of NOTIFY= is coindexed
    i[1, notify=n[2]] = 1
    ! the variable of NOTIFY= is an array
    i[1, notify=ns] = 1
    ! the variable of the assignment is an array, not supported yet
    ia_arr(1:2)[1, notify=n] = 1

    ! not coarrays (F2023 C1604 and C1612)
    block
        type(event_type) :: not_coarray_e
        type(notify_type) :: not_coarray_n
        type(lock_type) :: not_coarray_l
    end block

    ! event_query
    block
        integer :: c
        integer(2) :: c2
        integer(1) :: s1
        ! the event argument is not of type event_type
        call event_query(i, c)
        ! the event argument is coindexed
        call event_query(ev[1], c)
        ! the kind of count is smaller than default integer
        call event_query(ev, c2)
        ! stat is coindexed
        call event_query(ev, c, i[1])
        ! the decimal exponent range of stat is below four
        call event_query(ev, c, s1)
    end block
end program

subroutine move_alloc_errors(din, dout)
    implicit none
    integer, allocatable, intent(in) :: din(:)[:]
    integer, allocatable, intent(inout) :: dout(:)[:]
    integer, allocatable :: mv_a(:)[:], mv_b(:)[:,:], mv_c(:)
    integer, allocatable :: ms[:], mt[:]
    ! different coranks
    call move_alloc(mv_a, mv_b)
    ! a coarray and a variable that is not a coarray
    call move_alloc(mv_a, mv_c)
    ! coindexed arguments
    call move_alloc(ms[1], mt)
    call move_alloc(ms, mt[1])
    ! an INTENT(IN) dummy argument
    call move_alloc(din, mv_a)
    call move_alloc(mv_a, din)
    ! an INTENT(INOUT) dummy argument is fine
    call move_alloc(dout, mv_a)
end subroutine move_alloc_errors

subroutine notify_component_errors(nc)
    use iso_fortran_env, only: notify_type
    implicit none
    type :: t_with_notify
        type(notify_type) :: nv
        type(notify_type) :: nva(3)
    end type
    type :: t_with_coarray
        type(notify_type), allocatable :: cn(:)[:]
    end type
    type(t_with_coarray), intent(in) :: nc(2)
    type(t_with_notify), save :: c[*]
    integer, save :: v[*]
    ! a notify_type component of a derived type coarray
    v[1, notify=c%nv] = 1
    ! a coarray component of a derived type that is not a coarray
    v[1, notify=nc(1)%cn(1)] = 1
    ! an element of an array component
    v[1, notify=c%nva(3)] = 1
end subroutine notify_component_errors

subroutine image_selector_errors(c)
    use iso_fortran_env, only: team_type
    implicit none
    integer, intent(inout) :: c[*]
    integer(8) :: s8
    real :: sr
    integer :: sa(2)
    ! STAT= of another kind
    c[1, stat=s8] = 1
    ! STAT= of another type
    c[1, stat=sr] = 1
    ! STAT= that is an array
    c[1, stat=sa] = 1
    ! STAT= that is not a variable
    c[1, stat=0] = 1
    ! TEAM= that is not a team
    c[1, team=1] = 1
end subroutine image_selector_errors
