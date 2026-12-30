module select_type_internal_procedure_01_m
    ! SELECT TYPE and ASSOCIATE constructs, whose associate name is the name of
    ! the selector, in internal procedures. The hosts have assumed-shape dummy
    ! arguments, so they may be compiled in more than one version.
    implicit none
    type :: base_t
        integer :: id = 0
    end type
    type, extends(base_t) :: child_t
        real :: x(2) = 0
    end type
contains
    subroutine integrate_all(f, res)
        class(*), intent(in) :: f(:, :)
        complex, intent(out) :: res(:, :)
        real, allocatable :: w(:)
        integer :: i, k
        allocate(w(size(f, 2)))
        w = 2
        res = 0
        do k = 1, size(f, 1)
            res(k, 1) = integrate(w, f)
        end do
    contains
        function integrate(w, f) result(s)
            real, intent(in) :: w(:)
            class(*), intent(in) :: f(:, :)
            complex :: s
            s = size(f)
            select type (f)
            type is (real)
                do i = 1, size(w)
                    s = s + w(i)*f(k, i)
                end do
            type is (complex)
                s = s + sum(w*f(k, :))
            class default
                s = -1
            end select
        end function
    end subroutine

    subroutine scalar(v, res)
        class(base_t), intent(in) :: v
        integer, intent(out) :: res(:)
        res = 0
        call inner(v)
    contains
        subroutine inner(v)
            class(base_t), intent(in) :: v
            integer :: n
            n = v%id
            associate (n => n + 1)
                res(1) = n
                select type (v)
                type is (child_t)
                    associate (v => v%x, n => n + 1)
                        res(2) = nint(sum(v)) + n
                    end associate
                end select
            end associate
        end subroutine
    end subroutine
end module

program select_type_internal_procedure_01
    use select_type_internal_procedure_01_m
    implicit none
    real :: a(2, 3)
    complex :: z(2, 2)
    integer :: r(2), i
    a = reshape([(real(i), i=1, 6)], [2, 3])
    call integrate_all(a, z)
    if (z(1, 1) /= (24.0, 0.0) .or. z(2, 1) /= (30.0, 0.0)) error stop 1
    call integrate_all(a(:, 1:3:2), z)
    if (z(1, 1) /= (16.0, 0.0) .or. z(2, 1) /= (20.0, 0.0)) error stop 2
    call integrate_all(cmplx(a, -a), z)
    if (z(1, 1) /= (24.0, -18.0) .or. z(2, 1) /= (30.0, -24.0)) error stop 3
    call integrate_all(int(a), z)
    if (z(1, 1) /= (-1.0, 0.0)) error stop 4
    call scalar(base_t(4), r)
    if (any(r /= [5, 0])) error stop 5
    call scalar(child_t(4, [10.0, 20.0]), r)
    if (any(r /= [5, 36])) error stop 6
    print *, "ok"
end program
