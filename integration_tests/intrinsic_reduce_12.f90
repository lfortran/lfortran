! reduce with every kind of optional dummy as mask or identity, absent and
! present: assumed-shape, explicit-shape, scalar, pointer and allocatable
module intrinsic_reduce_12_m
    implicit none
    type :: t
        integer :: n
    end type
contains
    pure integer function add(x, y)
        integer, intent(in) :: x, y
        add = x + y
    end function

    pure function tadd(x, y) result(r)
        type(t), intent(in) :: x, y
        type(t) :: r
        r%n = x%n + y%n
    end function

    integer function m_shape(a, m)
        integer, intent(in) :: a(:)
        logical, intent(in), optional :: m(:)
        m_shape = reduce(a, add, mask=m, identity=-1)
    end function

    integer function m_explicit(a, m)
        integer, intent(in) :: a(4)
        logical, intent(in), optional :: m(4)
        m_explicit = reduce(a, add, mask=m, identity=-1)
    end function

    integer function m_scalar(a, m)
        integer, intent(in) :: a(:)
        logical, intent(in), optional :: m
        m_scalar = reduce(a, add, mask=m, identity=-1)
    end function

    integer function m_pointer(a, m)
        integer, intent(in) :: a(:)
        logical, intent(in), optional, pointer :: m(:)
        m_pointer = reduce(a, add, mask=m, identity=-1)
    end function

    integer function m_allocatable(a, m)
        integer, intent(in) :: a(:)
        logical, intent(in), optional, allocatable :: m(:)
        m_allocatable = reduce(a, add, mask=m, identity=-1)
    end function

    function m_allocatable_dim(g, m) result(r)
        integer, intent(in) :: g(:, :)
        logical, intent(in), optional, allocatable :: m(:, :)
        integer :: r(size(g, 2))
        r = reduce(g, add, 1, mask=m, identity=-1)
    end function

    integer function id_scalar(a, m, id)
        integer, intent(in) :: a(:)
        logical, intent(in) :: m(:)
        integer, intent(in), optional :: id
        id_scalar = reduce(a, add, mask=m, identity=id)
    end function

    integer function id_pointer(a, m, id)
        integer, intent(in) :: a(:)
        logical, intent(in) :: m(:)
        integer, intent(in), optional, pointer :: id
        id_pointer = reduce(a, add, mask=m, identity=id)
    end function

    integer function id_allocatable(a, m, id)
        integer, intent(in) :: a(:)
        logical, intent(in) :: m(:)
        integer, intent(in), optional, allocatable :: id
        id_allocatable = reduce(a, add, mask=m, identity=id)
    end function

    function id_struct_allocatable(a, m, id) result(r)
        type(t), intent(in) :: a(:)
        logical, intent(in) :: m(:)
        type(t), intent(in), optional, allocatable :: id
        type(t) :: r
        r = reduce(a, tadd, mask=m, identity=id)
    end function
end module

program intrinsic_reduce_12
    use intrinsic_reduce_12_m
    implicit none
    integer :: a(4), g(2, 3)
    integer, target :: it
    integer, pointer :: ip
    integer, allocatable :: ia
    logical :: keep(4), none(4)
    logical, target :: kt(4)
    logical, pointer :: kp(:)
    logical, allocatable :: ka(:), ga(:, :)
    type(t) :: ta(4), s
    type(t), allocatable :: tid

    a = [1, 2, 3, 4]
    keep = a > 2
    none = .false.

    if (m_shape(a) /= 10) error stop 1
    if (m_shape(a, keep) /= 7) error stop 2
    if (m_explicit(a) /= 10) error stop 3
    if (m_explicit(a, keep) /= 7) error stop 4
    if (m_scalar(a) /= 10) error stop 5
    if (m_scalar(a, .false.) /= -1) error stop 6
    if (m_pointer(a) /= 10) error stop 7
    kt = keep
    kp => kt
    if (m_pointer(a, kp) /= 7) error stop 8
    if (m_allocatable(a) /= 10) error stop 9
    allocate(ka(0:3))
    ka = a < 3
    if (m_allocatable(a, ka) /= 3) error stop 10

    g = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    if (any(m_allocatable_dim(g) /= [3, 7, 11])) error stop 11
    allocate(ga(-1:0, 5:7))
    ga = g /= 3 .and. g /= 4
    if (any(m_allocatable_dim(g, ga) /= [3, -1, 11])) error stop 12

    if (id_scalar(a, none, 5) /= 5) error stop 13
    if (id_scalar(a, keep) /= 7) error stop 14
    it = 6
    ip => it
    if (id_pointer(a, none, ip) /= 6) error stop 15
    if (id_pointer(a, keep) /= 7) error stop 16
    if (id_allocatable(a, keep) /= 7) error stop 17
    allocate(ia)
    ia = 8
    if (id_allocatable(a, none, ia) /= 8) error stop 18

    ta%n = a
    s = id_struct_allocatable(ta, keep)
    if (s%n /= 7) error stop 19
    allocate(tid)
    tid = t(9)
    s = id_struct_allocatable(ta, none, tid)
    if (s%n /= 9) error stop 20
    print *, m_allocatable(a, ka), s%n
end program
