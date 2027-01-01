program move_alloc_stat_01
    use iso_fortran_env, only: int16, int32, int64
    implicit none

    type :: base_t
        integer :: x = 0
    end type base_t

    type, extends(base_t) :: ext_t
        integer :: y = 0
    end type ext_t

    integer, allocatable :: a(:), b(:)
    integer, allocatable :: s1, s2
    integer, allocatable :: st_alloc
    character(:), allocatable :: c1, c2, msg_alloc
    type(base_t), allocatable :: d1, d2
    class(base_t), allocatable :: p1, p2
    integer :: st
    integer(int16) :: st16
    integer(int32) :: st32
    integer(int64) :: st64
    character(len=32) :: msg

    ! 1. Integer allocatable array with stat= keyword
    allocate(a(3))
    a = [10, 20, 30]
    st = -1
    call move_alloc(a, b, stat=st)
    if (st /= 0) error stop 1
    if (allocated(a)) error stop 2
    if (.not. allocated(b)) error stop 3
    if (size(b) /= 3) error stop 4
    if (any(b /= [10, 20, 30])) error stop 5

    ! 2. Positional stat and errmsg; errmsg must remain unchanged on success
    st = 99
    msg = "unchanged"
    call move_alloc(b, a, st, msg)
    if (st /= 0) error stop 6
    if (trim(msg) /= "unchanged") error stop 7
    if (allocated(b) .or. .not. allocated(a)) error stop 8
    if (any(a /= [10, 20, 30])) error stop 9

    ! 3. Keyword errmsg= only (without stat=)
    msg = "keep_me"
    call move_alloc(a, b, errmsg=msg)
    if (trim(msg) /= "keep_me") error stop 10
    if (allocated(a) .or. .not. allocated(b)) error stop 11

    ! 4. Reordered keyword arguments (from=, to=, errmsg=, stat=)
    st = 42
    msg = "still_here"
    call move_alloc(errmsg=msg, to=a, stat=st, from=b)
    if (st /= 0) error stop 12
    if (trim(msg) /= "still_here") error stop 13
    if (allocated(b) .or. .not. allocated(a)) error stop 14

    ! 5. Positional stat only (3 arguments)
    st = -7
    call move_alloc(a, b, st)
    if (st /= 0) error stop 15
    if (allocated(a) .or. .not. allocated(b)) error stop 16

    ! 6. Different integer kinds for stat (int16, int32, int64) and allocatable stat
    st16 = 5_int16
    call move_alloc(b, a, stat=st16)
    if (st16 /= 0_int16) error stop 17

    st32 = 5_int32
    call move_alloc(a, b, stat=st32)
    if (st32 /= 0_int32) error stop 18

    st64 = 5_int64
    call move_alloc(b, a, stat=st64)
    if (st64 /= 0_int64) error stop 19

    allocate(st_alloc)
    st_alloc = 123
    call move_alloc(a, b, stat=st_alloc)
    if (.not. allocated(st_alloc)) error stop 20
    if (st_alloc /= 0) error stop 21

    ! 7. Unallocated `from` moved to allocated `to`: `to` becomes unallocated, stat=0
    st = -9
    msg = "untouched"
    call move_alloc(a, b, stat=st, errmsg=msg)
    if (st /= 0) error stop 22
    if (trim(msg) /= "untouched") error stop 23
    if (allocated(a) .or. allocated(b)) error stop 24

    ! 8. Scalar allocatable
    allocate(s1, source=77)
    st = -1
    call move_alloc(s1, s2, stat=st)
    if (st /= 0) error stop 25
    if (allocated(s1) .or. .not. allocated(s2)) error stop 26
    if (s2 /= 77) error stop 27

    ! 9. Deferred-length character allocatable and allocatable errmsg
    c1 = "hello world"
    msg_alloc = "prev_msg"
    st = -2
    call move_alloc(c1, c2, stat=st, errmsg=msg_alloc)
    if (st /= 0) error stop 28
    if (allocated(c1) .or. .not. allocated(c2)) error stop 29
    if (c2 /= "hello world") error stop 30
    if (.not. allocated(msg_alloc)) error stop 31
    if (msg_alloc /= "prev_msg") error stop 32

    ! 10. Derived-type allocatable
    allocate(d1, source=base_t(123))
    st = -3
    msg = "derived_ok"
    call move_alloc(d1, d2, stat=st, errmsg=msg)
    if (st /= 0) error stop 33
    if (trim(msg) /= "derived_ok") error stop 34
    if (allocated(d1) .or. .not. allocated(d2)) error stop 35
    if (d2%x /= 123) error stop 36

    ! 11. Polymorphic allocatable (class)
    allocate(ext_t :: p1)
    select type (p1)
    type is (ext_t)
        p1%x = 11
        p1%y = 22
    end select
    st = -4
    msg = "poly_ok"
    call move_alloc(p1, p2, stat=st, errmsg=msg)
    if (st /= 0) error stop 37
    if (trim(msg) /= "poly_ok") error stop 38
    if (allocated(p1) .or. .not. allocated(p2)) error stop 39
    select type (p2)
    type is (ext_t)
        if (p2%x /= 11 .or. p2%y /= 22) error stop 40
    class default
        error stop 41
    end select

    ! 12. Non-constant length character errmsg in a subroutine
    call test_nonconst_errmsg(16)

    print *, "ok"

contains

    subroutine test_nonconst_errmsg(n)
        integer, intent(in) :: n
        integer, allocatable :: x(:), y(:)
        character(len=n) :: local_msg
        integer :: local_st

        allocate(x(2))
        x = [3, 4]
        local_st = 8
        local_msg = "nonconst"
        call move_alloc(x, y, stat=local_st, errmsg=local_msg)
        if (local_st /= 0) error stop 42
        if (trim(local_msg) /= "nonconst") error stop 43
        if (allocated(x) .or. .not. allocated(y)) error stop 44
        if (any(y /= [3, 4])) error stop 45
    end subroutine test_nonconst_errmsg

end program move_alloc_stat_01
