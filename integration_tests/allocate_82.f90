program allocate_82
    ! allocate(mold=) with a scalar mold of a numeric, logical or C pointer type
    use iso_c_binding, only: c_ptr, c_loc, c_associated, c_null_ptr
    implicit none
    type :: t
        real, allocatable :: x
        integer, allocatable :: n
    end type
    real, allocatable :: e, e2
    real(8), allocatable :: d
    integer, allocatable :: i
    integer(8), allocatable :: i8
    logical, allocatable :: l
    complex, allocatable :: c
    real, pointer :: p
    type(c_ptr), allocatable :: cp
    type(c_ptr) :: cq
    type(t) :: s
    real :: actual
    integer, target :: tgt
    integer :: stat

    actual = 1.0
    allocate(e, mold=actual)
    if (.not. allocated(e)) error stop
    e = 2.0
    if (abs(e - 2.0) > 1e-6) error stop
    if (abs(actual - 1.0) > 1e-6) error stop

    allocate(i, mold=5)
    if (.not. allocated(i)) error stop
    i = 7
    if (i /= 7) error stop

    allocate(i8, mold=huge(1_8))
    if (.not. allocated(i8)) error stop
    i8 = 2_8**40
    if (i8 /= 1099511627776_8) error stop

    allocate(l, mold=(actual == actual))
    if (.not. allocated(l)) error stop
    l = .false.
    if (l) error stop

    allocate(c, mold=(1.0, 2.0))
    if (.not. allocated(c)) error stop
    c = (3.0, 4.0)
    if (abs(c - (3.0, 4.0)) > 1e-6) error stop

    stat = -1
    allocate(d, mold=1.0d0, stat=stat)
    if (stat /= 0) error stop
    if (.not. allocated(d)) error stop
    d = 5.0d0
    if (abs(d - 5.0d0) > 1d-12) error stop

    allocate(e2, mold=e)
    if (.not. allocated(e2)) error stop
    e2 = 9.0
    if (abs(e2 - 9.0) > 1e-6) error stop
    if (abs(e - 2.0) > 1e-6) error stop

    nullify(p)
    allocate(p, mold=actual)
    if (.not. associated(p)) error stop
    p = 6.0
    if (abs(p - 6.0) > 1e-6) error stop
    deallocate(p)

    allocate(s%x, mold=e)
    allocate(s%n, mold=i)
    if (.not. allocated(s%x)) error stop
    if (.not. allocated(s%n)) error stop
    s%x = 8.0
    s%n = 11
    if (abs(s%x - 8.0) > 1e-6) error stop
    if (s%n /= 11) error stop

    cq = c_null_ptr
    allocate(cp, mold=cq)
    if (.not. allocated(cp)) error stop
    cp = c_loc(tgt)
    if (.not. c_associated(cp, c_loc(tgt))) error stop
    deallocate(cp)

    call check_equal(3.0, 4)
    call check_equal(-1.5, 0)
    print *, e, i, i8, l, c, d, e2, s%x, s%n

contains

    subroutine check_equal(actual, n)
        real, intent(in) :: actual
        integer, intent(in) :: n
        real, allocatable :: e, f
        integer, allocatable :: k
        allocate(e, f, mold=actual)
        allocate(k, mold=n + 1)
        if (.not. allocated(e)) error stop
        if (.not. allocated(f)) error stop
        if (.not. allocated(k)) error stop
        e = actual
        f = 2*actual
        k = n
        if (abs(e - actual) > 1e-6) error stop
        if (abs(f - 2*actual) > 1e-6) error stop
        if (k /= n) error stop
    end subroutine

end program
