! Scalar pointer and allocatable components where only their value is used:
! in subscripts, section bounds, extents, conversions and loop control.
module pointer_component_value_01_mod
    use iso_fortran_env, only: int64
    implicit none
    type :: sizes_t
        integer, pointer :: n => null()
        integer, pointer :: k => null()
        integer(int64), pointer :: n8 => null()
        integer, allocatable :: a
        real, pointer :: r => null()
        logical, pointer :: l => null()
    end type
    type :: outer_t
        type(sizes_t) :: s
        type(sizes_t), pointer :: p => null()
    end type
contains
    subroutine fill(n, k, x)
        integer, intent(in) :: n, k
        real, intent(inout) :: x(n, k)
        integer :: i, j
        do j = 1, k
            do i = 1, n
                x(i, j) = 10*i + j
            end do
        end do
    end subroutine

    ! an allocatable actual argument for an explicit-shape dummy
    subroutine sequence(s)
        type(sizes_t), intent(in) :: s
        real, allocatable :: x(:, :)
        allocate(x(s%n, s%k))
        x = 0
        call fill(s%n, s%k, x)
        if (any(x(2, :) /= [21., 22., 23.])) error stop 6
        x = 0
        call fill(s%n, s%k, x(:, :))
        if (any(x(1, :) /= [11., 12., 13.])) error stop 7
    end subroutine

    subroutine extents()
        type :: grid_t
            integer :: n
            integer, pointer :: k
        end type
        type(grid_t) :: g
        integer, target :: m(2)
        integer, allocatable :: y(:, :)
        m = [3, 1000]
        g%n = 2
        g%k => m(1)
        allocate(y(g%n, g%k))
        if (any(shape(y) /= [2, 3])) error stop 9
    end subroutine

    subroutine increment(i)
        integer, intent(inout) :: i
        i = i + 1
    end subroutine

    subroutine repoint(p, q)
        integer, pointer, intent(inout) :: p
        integer, pointer, intent(in) :: q
        p => q
    end subroutine
end module

program pointer_component_value_01
    use pointer_component_value_01_mod
    implicit none
    type(sizes_t), target :: s
    type(outer_t) :: o
    integer :: v(6), i, total, kept
    integer, pointer :: old
    integer :: c(2)
    real :: x
    real(8) :: d
    complex :: q
    integer(int64) :: m
    allocate(s%n, s%k, s%n8, s%a, s%r, s%l)
    s%n = 2
    s%k = 3
    s%n8 = 2
    s%a = 4
    s%r = 1.5
    s%l = .true.
    v = [10, 20, 30, 40, 50, 60]

    ! subscripts
    if (v(s%n) /= 20 .or. v(s%a) /= 40 .or. v(s%n8) /= 20) error stop 10
    v(s%n) = v(s%n) + 1
    if (v(2) /= 21) error stop 11
    v(s%n) = 20

    ! section bounds and strides
    if (sum(v(s%n:s%a)) /= 90) error stop 12
    if (sum(v(s%n8::s%k)) /= 70) error stop 13
    if (any(v(s%a:s%n:-1) /= [40, 30, 20])) error stop 14
    c = v(s%n:s%k)
    if (any(c /= [20, 30])) error stop 15

    ! conversions
    m = s%n + 1_int64
    if (m /= 3) error stop 16
    m = s%a + 1_int64
    if (m /= 5) error stop 17
    x = s%n + 0.5
    if (abs(x - 2.5) > 1e-6) error stop 18
    d = s%r
    if (abs(d - 1.5d0) > 1d-12) error stop 19
    i = int(s%r)
    if (i /= 1) error stop 20
    q = s%r
    if (abs(q - (1.5, 0.0)) > 1e-6) error stop 21

    ! control constructs
    total = 0
    do i = s%n, s%a, s%n
        total = total + i
    end do
    if (total /= 6) error stop 22
    select case (s%k)
    case (3)
        total = 1
    case default
        total = 0
    end select
    if (total /= 1) error stop 23
    if (.not. s%l) error stop 24

    ! nested components
    o%p => s
    o%s%n => s%k
    if (v(o%p%n) /= 20 .or. v(o%s%n) /= 30) error stop 25
    if (sum(v(o%p%n:o%s%n)) /= 50) error stop 26

    call sequence(s)
    ! extents in ALLOCATE after a component that is no pointer
    call extents()

    ! the pointer itself is still used where it is needed
    if (.not. associated(o%s%n, s%k)) error stop 28
    old => s%n
    call increment(s%n)
    kept = old
    call repoint(s%n, s%k)
    if (.not. associated(s%n, s%k)) error stop 29
    print *, s%n, s%a, max(s%n, 2), abs(s%r), kept

    if (s%n /= 3 .or. kept /= 3) error stop 30
    nullify(o%s%n, o%p)
    deallocate(old, s%k, s%n8, s%r, s%l)
end program
