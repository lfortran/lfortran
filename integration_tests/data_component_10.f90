module data_component_10_m
    ! DATA for components of large structures. The components without a DATA
    ! value keep their default initial values.
    implicit none
    type :: inner_t
        integer :: a = 1
        real(8) :: b = 2
    end type
    type :: item_t
        integer :: k
        type(inner_t) :: f(100000) = inner_t(5)
        character(4) :: c = 'xy'
    end type
    type :: plain_t
        integer :: k
        integer :: f(200000)
    end type
    type(item_t) :: v(3), scalar
    data v(2)%k, v(3)%f(100000)%a /3, 7/, scalar%k /4/
    data v(1)%f(3)%b /8d0/, scalar%c(3:3) /'z'/
contains
    subroutine check(item, k, first, last)
        type(item_t), intent(in) :: item
        integer, intent(in) :: k, last
        real(8), intent(in) :: first
        if (k /= 0 .and. item%k /= k) error stop 1
        if (any(item%f(:99999)%a /= 5) .or. item%f(100000)%a /= last) error stop 2
        if (item%f(3)%b /= first) error stop 3
        if (any(item%f(4:)%b /= 2)) error stop 4
    end subroutine
end module

program data_component_10
    use data_component_10_m
    implicit none
    type(item_t) :: p(2)
    type(plain_t) :: q(2)
    integer :: i
    data p(2)%k /6/, p(1)%f(100000)%a /9/
    data q(2)%k /1/, (q(1)%f(i), i = 199999, 200000) /2, 3/
    call check(v(1), 0, 8d0, 5)
    call check(v(2), 3, 2d0, 5)
    call check(v(3), 0, 2d0, 7)
    call check(scalar, 4, 2d0, 5)
    if (v(1)%c /= 'xy' .or. scalar%c(3:3) /= 'z') error stop 5
    call check(p(1), 0, 2d0, 9)
    call check(p(2), 6, 2d0, 5)
    if (q(2)%k /= 1 .or. any(q(1)%f(199999:) /= [2, 3])) error stop 6
    call saved(1)
    call saved(2)
contains
    subroutine saved(n)
        integer, intent(in) :: n
        type(item_t) :: s
        type(plain_t) :: r(2)
        data s%k /10/, r(2)%f(200000) /20/
        call check(s, 9 + n, 2d0, 5)
        if (r(2)%f(200000) /= 19 + n) error stop 7
        s%k = s%k + 1
        r(2)%f(200000) = r(2)%f(200000) + 1
    end subroutine
end program
