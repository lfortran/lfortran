! The callers of a procedure whose pointer dummy argument is used in a parallel
! region: a module procedure, an internal procedure, a parallel region of
! another module and the main program.
module openmp_pointer_dummy_callers_01_a
    implicit none
contains
    subroutine fill(a, s)
        integer, pointer, intent(in) :: a(:)
        integer, intent(in) :: s
        integer :: i
        !$omp parallel do
        do i = 1, size(a)
            a(i) = s*i
        end do
        !$omp end parallel do
    end subroutine

    integer function total(a) result(r)
        integer, pointer, intent(in) :: a(:)
        integer :: i
        r = 0
        !$omp parallel do reduction(+:r)
        do i = 1, size(a)
            r = r + a(i)
        end do
        !$omp end parallel do
    end function

    subroutine same_module(r)
        integer, intent(out) :: r
        integer, pointer :: p(:)
        allocate(p(4))
        call fill(p, 2)
        r = total(p)
        deallocate(p)
    end subroutine
end module

module openmp_pointer_dummy_callers_01_b
    use openmp_pointer_dummy_callers_01_a, only: fill, total
    implicit none
contains
    subroutine other_module(r)
        integer, intent(out) :: r
        integer, target :: t(5)
        t = 0
        call fill(t, 3)
        r = sum(t)
    end subroutine

    subroutine internal_procedure(r)
        integer, intent(out) :: r
        call inner()
    contains
        subroutine inner()
            integer, pointer :: p(:)
            allocate(p(6))
            call fill(p, 1)
            r = total(p)
            deallocate(p)
        end subroutine
    end subroutine

    subroutine in_region(r)
        integer, intent(out) :: r(3)
        integer, pointer :: p(:)
        integer :: k
        !$omp parallel do private(p)
        do k = 1, 3
            allocate(p(k + 1))
            call fill(p, k)
            r(k) = sum(p)
            deallocate(p)
        end do
        !$omp end parallel do
    end subroutine
end module

program openmp_pointer_dummy_callers_01
    use openmp_pointer_dummy_callers_01_a
    use openmp_pointer_dummy_callers_01_b
    implicit none
    integer, pointer :: q(:)
    integer :: r, v(3)

    call same_module(r)
    if (r /= 20) error stop 1
    call other_module(r)
    if (r /= 45) error stop 2
    call internal_procedure(r)
    if (r /= 21) error stop 3
    call in_region(v)
    if (any(v /= [3, 12, 30])) error stop 4
    allocate(q(10))
    call fill(q, 1)
    if (total(q) /= 55) error stop 5
    if (q(10) /= 10) error stop 6
    deallocate(q)
end program
