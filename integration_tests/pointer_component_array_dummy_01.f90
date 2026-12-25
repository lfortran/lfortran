! A scalar pointer or allocatable component as the actual argument of an array
! dummy (accepted as an extension, like for a pointer variable): the dummy
! starts at the target of the component.
module pointer_component_array_dummy_01_m
    implicit none
    type :: pair
        integer :: a, b
    end type
    type :: inner
        real(8), pointer :: d
        type(pair), pointer :: q
    end type
    type :: field
        character(len=8) :: name
        real, pointer :: p
        integer, pointer :: i
        real, allocatable :: s
        type(inner) :: in
    end type
    type(field), target :: tab(3, 2)
end module

program pointer_component_array_dummy_01
    use pointer_component_array_dummy_01_m
    implicit none
    real, target :: x(6)
    real(8), target :: d(4)
    integer, target :: m(2, 3)
    type(pair), target :: q(2)
    real :: buf(6)
    integer :: j

    x = [(real(j), j = 1, 6)]
    d = [(10d0*j, j = 1, 4)]
    m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    q = [pair(1, 2), pair(3, 4)]
    j = 2
    tab(3, j)%p => x(1)
    tab(3, j)%i => m(1, 1)
    tab(3, j)%in%d => d(2)
    tab(3, j)%in%q => q(1)
    allocate(tab(3, j)%s)
    tab(3, j)%s = 7.0

    buf = 0
    call copy_explicit(tab(3, j)%p, buf, 6)
    if (any(buf /= x)) error stop
    buf = 0
    call copy_assumed_size(tab(3, j)%p, buf, 6)
    if (any(buf /= x)) error stop
    buf = 0
    call copy_fixed(tab(3, j)%p, buf)
    if (any(buf /= x)) error stop

    call scale2(tab(3, j)%p, 2, 3)
    if (any(x /= [1., 4., 3., 8., 5., 12.])) error stop
    call add_one(tab(3, j)%i, 2, 3)
    if (any(m /= reshape([2, 3, 4, 5, 6, 7], [2, 3]))) error stop
    call negate(tab(3, j)%in%d, 3)
    if (any(d /= [10d0, -20d0, -30d0, -40d0])) error stop
    call swap(tab(3, j)%in%q, 2)
    if (q(1)%a /= 2 .or. q(1)%b /= 1 .or. q(2)%a /= 4 .or. q(2)%b /= 3) error stop
    call scale2(tab(3, j)%s, 1, 1)
    if (tab(3, j)%s /= 7.0) error stop
    call add_scalar(tab(3, j)%s)
    call add_scalar(tab(3, j)%p)
    if (tab(3, j)%s /= 8.0 .or. x(1) /= 2.0 .or. x(2) /= 4.0) error stop
end program

subroutine copy_explicit(f, l, n)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: f(n)
    real, intent(out) :: l(n)
    l = f
end subroutine

subroutine copy_assumed_size(f, l, n)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: f(*)
    real, intent(out) :: l(*)
    l(1:n) = f(1:n)
end subroutine

subroutine copy_fixed(f, l)
    implicit none
    real, intent(in) :: f(6)
    real, intent(out) :: l(6)
    l = f
end subroutine

subroutine scale2(f, n1, n2)
    implicit none
    integer, intent(in) :: n1, n2
    real, intent(inout) :: f(n1, n2)
    integer :: i, j
    do j = 1, n2
        do i = 1, n1
            f(i, j) = f(i, j)*i
        end do
    end do
end subroutine

subroutine add_one(f, n1, n2)
    implicit none
    integer, intent(in) :: n1, n2
    integer, intent(inout) :: f(n1, n2)
    f = f + 1
end subroutine

subroutine negate(f, n)
    implicit none
    integer, intent(in) :: n
    real(8), intent(inout) :: f(n)
    f = -f
end subroutine

subroutine swap(f, n)
    use pointer_component_array_dummy_01_m, only: pair
    implicit none
    integer, intent(in) :: n
    type(pair), intent(inout) :: f(n)
    integer :: i, t
    do i = 1, n
        t = f(i)%a
        f(i)%a = f(i)%b
        f(i)%b = t
    end do
end subroutine

subroutine add_scalar(f)
    implicit none
    real, intent(inout) :: f
    f = f + 1
end subroutine
