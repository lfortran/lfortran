module array_constructor_nested_implied_do_01_m
    ! A reduction of an array constructor, whose items reference functions,
    ! is itself an item of an array constructor
    implicit none
    type :: part_t
        integer :: n = 0
    contains
        procedure :: load
        procedure :: is_mine
    end type
contains
    pure integer function load(self, k)
        class(part_t), intent(in) :: self
        integer, intent(in) :: k
        load = self%n*k
    end function

    pure logical function is_mine(self, k)
        class(part_t), intent(in) :: self
        integer, intent(in) :: k
        is_mine = self%n > k
    end function

    pure integer function times(a, b)
        integer, intent(in) :: a, b
        times = a*b
    end function
end module

program array_constructor_nested_implied_do_01
    use array_constructor_nested_implied_do_01_m
    implicit none
    type(part_t) :: p(3)
    integer :: v(3), r(4), i, k, n
    integer, allocatable :: a(:)
    p(1)%n = 1
    p(2)%n = 2
    p(3)%n = 3
    v = [1, 2, 3]
    n = 4
    r = [(sum([(times(v(i), k), i=1, 3)]), k=1, 4)]
    if (any(r /= [6, 12, 18, 24])) error stop 1
    allocate(a(n))
    a = [(maxval([(times(v(i), k), i=1, size(v))]), k=1, n)]
    if (any(a /= [3, 6, 9, 12])) error stop 2
    if (maxval([(sum([(p(i)%load(k), i=1, size(p))]), k=1, n)]) /= 24) error stop 3
    if (count([(sum([(p(i)%load(k), i=1, size(p))]) == 12, k=1, n)]) /= 1) error stop 4
    if (minval([(sum(pack([(p(i)%load(k), i=1, size(p))], &
        [(p(i)%is_mine(k), i=1, size(p))])), k=1, 2)]) /= 5) error stop 5
    if (count([(all([(p(i)%load(k), i=1, size(p))] <= 6), k=1, n)]) /= 2) error stop 6
    ! the bounds of the inner loop depend on the outer one
    r = [(sum([(times(v(i), k), i=1, min(k, 3)), 100]), k=1, 4)]
    if (any(r /= [101, 106, 118, 124])) error stop 7
    print *, "ok"
end program
