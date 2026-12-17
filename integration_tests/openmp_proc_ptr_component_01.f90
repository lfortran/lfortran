module openmp_proc_ptr_component_01_mod
    implicit none

    abstract interface
        subroutine sub_iface(x, y)
            integer, intent(in) :: x
            integer, intent(out) :: y
        end subroutine
        integer function fn_iface(x)
            integer, intent(in) :: x
        end function
    end interface

    type :: holder_t
        integer :: k = 3
        procedure(sub_iface), pointer, nopass :: sub => null()
        procedure(fn_iface), pointer, nopass :: fn => null()
        procedure(scale_sub), pointer, pass :: psub => null()
    end type

contains

    subroutine double_sub(x, y)
        integer, intent(in) :: x
        integer, intent(out) :: y
        y = 2*x
    end subroutine

    integer function triple_fn(x)
        integer, intent(in) :: x
        triple_fn = 3*x
    end function

    integer function quad_fn(x)
        integer, intent(in) :: x
        quad_fn = 4*x
    end function

    subroutine scale_sub(self, x, y)
        class(holder_t), intent(in) :: self
        integer, intent(in) :: x
        integer, intent(out) :: y
        y = self%k*x
    end subroutine

end module

program openmp_proc_ptr_component_01
    use openmp_proc_ptr_component_01_mod
    implicit none
    integer, parameter :: n = 100
    type(holder_t) :: h, hs(3)
    integer :: a(n), b(n), c(n), d(n), e(n), i, y

    h%sub => double_sub
    h%fn => triple_fn
    h%psub => scale_sub
    hs(2)%sub => double_sub
    hs(2)%fn => triple_fn
    hs(2)%k = 5
    hs(2)%psub => scale_sub

    ! Subroutine and function pointer components of a scalar holder
    !$omp parallel do private(y) shared(h, a, b)
    do i = 1, n
        call h%sub(i, y)
        a(i) = y
        b(i) = h%fn(i)
    end do
    !$omp end parallel do
    do i = 1, n
        if (a(i) /= 2*i) error stop 1
        if (b(i) /= 3*i) error stop 2
    end do

    ! Components of an array element holder, no data-sharing clauses
    a = 0
    b = 0
    !$omp parallel do
    do i = 1, n
        call hs(2)%sub(i, a(i))
        b(i) = hs(2)%fn(i) + 1
    end do
    !$omp end parallel do
    do i = 1, n
        if (a(i) /= 2*i) error stop 3
        if (b(i) /= 3*i + 1) error stop 4
    end do

    ! PASS procedure pointer components
    !$omp parallel do private(y)
    do i = 1, n
        call h%psub(i, y)
        c(i) = y
        call hs(2)%psub(i, d(i))
    end do
    !$omp end parallel do
    do i = 1, n
        if (c(i) /= 3*i) error stop 5
        if (d(i) /= 5*i) error stop 6
    end do

    ! Separate parallel and do constructs
    e = 0
    !$omp parallel private(y)
    !$omp do
    do i = 1, n
        call h%sub(i, y)
        e(i) = y + hs(2)%fn(i)
    end do
    !$omp end do
    !$omp end parallel
    do i = 1, n
        if (e(i) /= 5*i) error stop 7
    end do

    ! firstprivate holder: the private copy keeps the associations
    a = 0
    b = 0
    !$omp parallel do private(y) firstprivate(h)
    do i = 1, n
        call h%sub(i, y)
        a(i) = y
        b(i) = h%fn(i)
    end do
    !$omp end parallel do
    do i = 1, n
        if (a(i) /= 2*i) error stop 8
        if (b(i) /= 3*i) error stop 9
    end do

    ! private holder associated inside the region; with OpenMP the original
    ! is unchanged (the check is conditionally compiled, since without OpenMP
    ! the loop reassociates the original)
    c = 0
    !$omp parallel do private(h)
    do i = 1, n
        h%fn => quad_fn
        c(i) = h%fn(i)
    end do
    !$omp end parallel do
    do i = 1, n
        if (c(i) /= 4*i) error stop 10
    end do
    !$ if (h%fn(3) /= 9) error stop 11

    print *, "ok"
end program
