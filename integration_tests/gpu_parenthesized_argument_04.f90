module gpu_parenthesized_argument_04_m
    ! Polymorphic and array VALUE dummy arguments of procedures called in a loop that can
    ! run on a GPU, where an object with allocatable components cannot be copied:
    ! `scaled` only reads its dummy argument and gets the variable itself, while
    ! `moved` and `bumped` define theirs and get a copy. So does `store_next`, while
    ! `total` only reads its array.
    implicit none
    type :: point_t
        integer :: k = 0
    contains
        procedure :: bumped
    end type
    type :: net_t
        real, allocatable :: a(:)
        integer :: k = 2
    end type
contains
    pure real function scaled(net, i)
        class(net_t), value :: net
        integer, intent(in) :: i
        associate (k => net%k)
            scaled = k*net%a(i)
        end associate
    end function

    pure real function moved(p)
        class(point_t), value :: p
        associate (k => p%k)
            k = k + 1
        end associate
        moved = p%k
    end function

    pure integer function bumped(self, i)
        class(point_t), value :: self
        integer, intent(in) :: i
        self%k = self%k + 1
        bumped = self%k*i
    end function

    pure integer function total(p)
        type(point_t), value :: p(2)
        total = p(1)%k + p(2)%k
    end function

    pure subroutine store_next(p, k)
        type(point_t), value :: p(2)
        integer, intent(out) :: k
        p(2)%k = p(2)%k + 1
        k = p(1)%k + p(2)%k
    end subroutine
end module

program gpu_parenthesized_argument_04
    use gpu_parenthesized_argument_04_m
    implicit none
    integer, parameter :: n = 32
    integer :: i, d(n), e(n), f(n)
    real :: r(n), s(n)
    type(point_t) :: p(n), y, q(2, n)
    type(net_t) :: net

    do i = 1, n
        p(i)%k = i
    end do
    y%k = 2
    allocate(net%a(n))
    net%a = [(real(i), i = 1, n)]
    do concurrent (i = 1:n)
        r(i) = scaled(net, i)
    end do
    do concurrent (i = 1:n)
        s(i) = moved(p(i))
        d(i) = y%bumped(i)
    end do
    do i = 1, n
        if (abs(r(i) - 2*i) > 1e-5) error stop 1
        if (abs(s(i) - (i + 1)) > 1e-5) error stop 2
        if (p(i)%k /= i) error stop 3
        if (d(i) /= 3*i) error stop 4
    end do
    if (net%k /= 2) error stop 5
    if (y%k /= 2) error stop 6
    do i = 1, n
        q(1, i)%k = i
        q(2, i)%k = 2*i
    end do
    do concurrent (i = 1:n)
        e(i) = total(q(:, i))
        call store_next(q(:, i), f(i))
    end do
    do i = 1, n
        if (e(i) /= 3*i) error stop 7
        if (f(i) /= 3*i + 1) error stop 8
        if (q(2, i)%k /= 2*i) error stop 9
    end do
    print *, "ok"
end program
