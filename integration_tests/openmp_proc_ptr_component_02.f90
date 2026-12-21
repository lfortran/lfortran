program openmp_proc_ptr_component_02
    ! Procedure pointer components of derived types declared in a program
    ! and in an internal procedure, called inside OpenMP regions
    implicit none

    abstract interface
        integer function fn_iface(x)
            integer, intent(in) :: x
        end function
    end interface

    type :: holder_t
        integer :: k = 1
        procedure(fn_iface), pointer, nopass :: g => null()
    end type

    integer, parameter :: n = 16
    type(holder_t) :: h
    integer :: a(n), b(n), c(n), d(n), s, i

    h%g => f2

    ! firstprivate: the private copy keeps the association
    !$omp parallel do firstprivate(h)
    do i = 1, n
        a(i) = h%g(i)
    end do
    !$omp end parallel do
    do i = 1, n
        if (a(i) /= 2*i) error stop 1
    end do

    ! private: the private copy is associated inside the region. With OpenMP
    ! the original is unchanged; the checks of the original are conditionally
    ! compiled, since without OpenMP the loops reassociate the original.
    !$omp parallel do private(h)
    do i = 1, n
        h%g => f5
        b(i) = h%g(i)
    end do
    !$omp end parallel do
    do i = 1, n
        if (b(i) /= 5*i) error stop 2
    end do
    !$ if (h%g(3) /= 6) error stop 3
    h%g => f2

    ! firstprivate with reassociation inside separate parallel and do
    !$omp parallel firstprivate(h)
    !$omp do
    do i = 1, n
        if (mod(i, 2) == 0) then
            h%g => f5
        else
            h%g => f2
        end if
        c(i) = h%g(i)
    end do
    !$omp end do
    !$omp end parallel
    do i = 1, n
        if (mod(i, 2) == 0) then
            if (c(i) /= 5*i) error stop 4
        else
            if (c(i) /= 2*i) error stop 5
        end if
    end do
    !$ if (h%g(3) /= 6) error stop 6
    h%g => f2

    ! firstprivate with a reduction, and a call from an internal function
    s = 0
    !$omp parallel do firstprivate(h) reduction(+:s)
    do i = 1, n
        s = s + h%g(i)
        d(i) = inner(i)
    end do
    !$omp end parallel do
    if (s /= 2*n*(n + 1)/2) error stop 7
    do i = 1, n
        if (d(i) /= 2*i) error stop 8
    end do

    call local_type_sub()
    print *, "ok"

contains

    integer function f2(x)
        integer, intent(in) :: x
        f2 = 2*x
    end function

    integer function f5(x)
        integer, intent(in) :: x
        f5 = 5*x
    end function

    integer function inner(x)
        integer, intent(in) :: x
        inner = h%g(x)
    end function

    subroutine local_type_sub()
        type :: local_t
            procedure(fn_iface), pointer, nopass :: q => null()
        end type
        type(local_t) :: l
        integer :: e(n), j
        l%q => f5
        !$omp parallel do
        do j = 1, n
            e(j) = l%q(j) + h%g(j)
        end do
        !$omp end parallel do
        do j = 1, n
            if (e(j) /= 7*j) error stop 9
        end do
    end subroutine

end program
