module openmp_142_m
    implicit none

    type :: t
        integer :: v = 0
    contains
        procedure :: f => t_f
        procedure :: add_to => t_add_to
        procedure, private :: t_ne
        generic :: operator(/=) => t_ne
    end type t

contains

    integer function t_f(self, k)
        class(t), intent(in) :: self
        integer, intent(in) :: k
        t_f = self%v * k
    end function t_f

    subroutine t_add_to(self, k, res)
        class(t), intent(in) :: self
        integer, intent(in) :: k
        integer, intent(out) :: res
        res = self%v + k
    end subroutine t_add_to

    logical function t_ne(a, b)
        class(t), intent(in) :: a, b
        t_ne = (a%v /= b%v)
    end function t_ne

end module openmp_142_m

program openmp_142
    use openmp_142_m
    implicit none

    integer :: i, a(4), b(4), c(4), flag
    type(t) :: x, y

    x%v = 3
    y%v = 5
    a = 0
    b = 0
    c = 0
    flag = 0

    ! Direct type-bound function and subroutine calls in parallel do
    !$omp parallel do
    do i = 1, 4
        a(i) = x%f(i)
        call x%add_to(i, b(i))
    end do
    !$omp end parallel do

    ! Type-bound call inside a contained function called from parallel do
    !$omp parallel do
    do i = 1, 4
        c(i) = work(i)
    end do
    !$omp end parallel do

    ! Type-bound generic operator (/=) inside parallel/master
    !$omp parallel shared(x, y, flag)
    !$omp master
    if (x /= y) then
        flag = 42
    end if
    !$omp end master
    !$omp end parallel

    do i = 1, 4
        if (a(i) /= 3 * i) error stop 1
        if (b(i) /= 3 + i) error stop 2
        if (c(i) /= 3 * i) error stop 3
    end do
    if (flag /= 42) error stop 4

    print *, a
    print *, b
    print *, c
    print *, flag

contains

    integer function work(k)
        integer, intent(in) :: k
        type(t) :: local_x
        local_x%v = 3
        work = local_x%f(k)
    end function work

end program openmp_142
