! reduce with an optional dummy as mask or identity: an absent one acts as
! if it were not given
module intrinsic_reduce_09_m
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

    integer function by_keyword(a, m, id)
        integer, intent(in) :: a(:)
        logical, intent(in), optional :: m(:)
        integer, intent(in), optional :: id
        by_keyword = reduce(a, add, mask=m, identity=id)
    end function

    integer function by_position(a, m)
        integer, intent(in) :: a(:)
        logical, intent(in), optional :: m(:)
        by_position = reduce(a, add, m)
    end function

    function by_dim(g, m) result(r)
        integer, intent(in) :: g(:, :)
        logical, intent(in), optional :: m(:, :)
        integer :: r(size(g, 2))
        r = reduce(g, add, 1, m, -1)
    end function

    function struct_sum(a, m, id) result(r)
        type(t), intent(in) :: a(:)
        logical, intent(in) :: m(:)
        type(t), intent(in), optional :: id
        type(t) :: r
        r = reduce(a, tadd, mask=m, identity=id)
    end function
end module

program intrinsic_reduce_09
    use intrinsic_reduce_09_m
    implicit none
    integer :: a(3), g(2, 3)
    logical :: keep(3), none(3), gkeep(2, 3)
    type(t) :: ta(3), s

    a = [1, 2, 3]
    keep = [.true., .false., .true.]
    none = .false.
    if (by_keyword(a) /= 6) error stop 1
    if (by_keyword(a, keep) /= 4) error stop 2
    if (by_keyword(a, id=10) /= 6) error stop 3
    if (by_keyword(a, none, 10) /= 10) error stop 4
    if (by_position(a) /= 6) error stop 5
    if (by_position(a, keep) /= 4) error stop 6

    g = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    if (any(by_dim(g) /= [3, 7, 11])) error stop 7
    gkeep = g /= 3 .and. g /= 4
    if (any(by_dim(g, gkeep) /= [3, -1, 11])) error stop 8

    ta%n = a
    s = struct_sum(ta, keep)
    if (s%n /= 4) error stop 9
    s = struct_sum(ta, none, t(-5))
    if (s%n /= -5) error stop 10
    print *, by_keyword(a), by_dim(g, gkeep), s%n
end program
