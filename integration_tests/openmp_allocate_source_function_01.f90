! The source or mold of an ALLOCATE statement in a parallel construct
! references a function. The values that are evaluated before the statement
! belong to one thread.
module openmp_allocate_source_function_01_mod
    implicit none
    integer, parameter :: n = 5000
    type :: item
        integer, allocatable :: elem, expr, whole, list(:)
        character(:), allocatable :: text, repeated, joined, blank
    end type
contains
    ! mod(k, 50) + 1, slowly
    pure integer function f(k)
        integer, intent(in) :: k
        integer :: i
        f = mod(k, 50) + 1
        do i = 1, 200
            f = f + mod(i*k, 2) - mod(i*k, 2)
        end do
    end function

    ! Variables with names that the compiler may also choose
    subroutine check_names()
        integer :: lfortran_tmp, lfortran_tmp_1, lfortran_tmp_alloc_len, k, x(n), y(n)
        integer, allocatable :: s
        lfortran_tmp = 100
        lfortran_tmp_1 = 1000
        lfortran_tmp_alloc_len = 3
        !$omp parallel do private(s)
        do k = 1, n
            allocate(s, source=f(k) + lfortran_tmp + lfortran_tmp_1)
            x(k) = s
            deallocate(s)
        end do
        !$omp end parallel do
        do k = 1, n
            if (x(k) /= f(k) + 1100) error stop
        end do
        do concurrent (k = 1:n)
            block
                integer, allocatable :: t
                character(:), allocatable :: c, d
                allocate(t, source=f(k) + lfortran_tmp + lfortran_tmp_1)
                x(k) = t
                allocate(character(f(k) + lfortran_tmp_alloc_len) :: c, d)
                y(k) = len(c) + len(d)
            end block
        end do
        do k = 1, n
            if (x(k) /= f(k) + 1100) error stop
            if (y(k) /= 2*(f(k) + 3)) error stop
        end do
    end subroutine

    subroutine check(x)
        type(item), intent(in) :: x(n)
        integer :: k, m
        do k = 1, n
            m = mod(k, 50) + 1
            if (x(k)%elem /= 2*m) error stop
            if (x(k)%expr /= m + 1) error stop
            if (x(k)%whole /= m) error stop
            if (size(x(k)%list) /= m) error stop
            if (x(k)%list(m) /= 2*m) error stop
            if (len(x(k)%text) /= m) error stop
            if (x(k)%text /= part(m)) error stop
            if (len(x(k)%repeated) /= 2*m) error stop
            if (x(k)%repeated /= repeat("ab", m)) error stop
            if (len(x(k)%joined) /= m + 1) error stop
            if (x(k)%joined /= part(m) // "x") error stop
            if (len(x(k)%blank) /= m) error stop
        end do
    end subroutine

    function part(m) result(r)
        integer, intent(in) :: m
        character(m) :: r
        integer :: i
        do i = 1, m
            r(i:i) = merge("a", "b", mod(i, 2) == 1)
        end do
    end function
end module

program openmp_allocate_source_function_01
    use openmp_allocate_source_function_01_mod
    implicit none
    type(item), allocatable :: x(:), y(:), z(:)
    character(60) :: letters
    integer :: numbers(60), k, j

    letters = repeat("ab", 30)
    numbers = [(2*k, k = 1, 60)]
    allocate(x(n), y(n), z(n))

    !$omp parallel do
    do k = 1, n
        allocate(x(k)%elem, source=numbers(f(k)))
        allocate(x(k)%expr, source=f(k) + 1)
        allocate(x(k)%whole, source=f(k))
        allocate(x(k)%list, source=numbers(1:f(k)))
        allocate(x(k)%text, source=letters(1:f(k)))
        allocate(x(k)%repeated, source=repeat("ab", f(k)))
        allocate(x(k)%joined, source=letters(1:f(k)) // "x")
        allocate(x(k)%blank, mold=letters(1:f(k)))
    end do
    !$omp end parallel do
    call check(x)

    ! a loop in the construct
    !$omp parallel private(j)
    !$omp do
    do k = 1, n, 50
        do j = k, k + 49
            allocate(y(j)%elem, source=numbers(f(j)))
            allocate(y(j)%expr, source=f(j) + 1)
            allocate(y(j)%whole, source=f(j))
            allocate(y(j)%list, source=numbers(1:f(j)))
            if (j > 0) allocate(y(j)%text, source=letters(1:f(j)))
            allocate(y(j)%repeated, source=repeat("ab", f(j)))
            allocate(y(j)%joined, source=letters(1:f(j)) // "x")
            allocate(y(j)%blank, mold=letters(1:f(j)))
        end do
    end do
    !$omp end do
    !$omp end parallel
    call check(y)

    do concurrent (k = 1:n)
        allocate(z(k)%elem, source=numbers(f(k)))
        allocate(z(k)%expr, source=f(k) + 1)
        allocate(z(k)%whole, source=f(k))
        allocate(z(k)%list, source=numbers(1:f(k)))
        allocate(z(k)%text, source=letters(1:f(k)))
        allocate(z(k)%repeated, source=repeat("ab", f(k)))
        allocate(z(k)%joined, source=letters(1:f(k)) // "x")
        allocate(z(k)%blank, mold=letters(1:f(k)))
    end do
    call check(z)
    call check_names()
    print *, "ok"
end program
