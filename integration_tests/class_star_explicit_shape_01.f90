! An array actual of a type other than class(*) associated with an
! explicit-shape class(*) array dummy keeps its dynamic type and its element
! data (#14823).
module class_star_explicit_shape_01_m
    implicit none
    type :: t
        integer :: i = 0
    end type
    type, extends(t) :: e
        integer :: j = 0
    end type
contains
    subroutine s(n, x, k)
        integer, intent(in) :: n, k
        class(*), intent(in) :: x(n)
        if (size(x) /= n) error stop 1
        call check(x, k)
    end subroutine

    subroutine s3(x, k)
        integer, intent(in) :: k
        class(*), intent(in) :: x(3)
        if (size(x) /= 3) error stop 2
        call check(x, k)
    end subroutine

    ! k = 1: integer [1, 3, 5, ...], 2: real [1.5, 3.5, 5.5, ...],
    ! 3: type(t) [10, 20, 30, ...], 4: type(e) with i = [10, 20, 30, ...]
    ! and j = [11, 21, 31, ...]
    subroutine check(z, k)
        class(*), intent(in) :: z(:)
        integer, intent(in) :: k
        integer :: j
        select type (z)
        type is (integer)
            if (k /= 1) error stop 10
            do j = 1, size(z)
                if (z(j) /= 2*j - 1) error stop 11
            end do
        type is (real)
            if (k /= 2) error stop 20
            do j = 1, size(z)
                if (abs(z(j) - (2*j - 0.5)) > 1e-6) error stop 21
            end do
        type is (e)
            if (k /= 4) error stop 50
            do j = 1, size(z)
                if (z(j)%i /= 10*j) error stop 51
                if (z(j)%j /= 10*j + 1) error stop 52
            end do
        type is (t)
            if (k /= 3) error stop 30
            do j = 1, size(z)
                if (z(j)%i /= 10*j) error stop 31
            end do
        class default
            error stop 40
        end select
    end subroutine
end module

program class_star_explicit_shape_01
    use class_star_explicit_shape_01_m
    implicit none
    integer :: a(3), b(6), m(2, 2), j
    integer, allocatable :: c(:)
    real :: r(3)
    type(t) :: d(3)
    class(t), allocatable :: ce(:)

    a = [1, 3, 5]
    call s(3, a, 1)
    call s3(a, 1)

    b = [0, 1, 3, 5, 0, 0]
    call s(3, b(2:4), 1)
    call s3(b(2:4), 1)

    m = reshape([1, 3, 5, 7], [2, 2])
    call s(4, m, 1)
    call s3(m, 1)

    allocate(c(4))
    c = [1, 3, 5, 7]
    call s(4, c, 1)
    call s3(c, 1)

    r = [(2*j - 0.5, j = 1, 3)]
    call s(3, r, 2)
    call s3(r, 2)

    d%i = [10, 20, 30]
    call s(3, d, 3)
    call s3(d, 3)

    allocate(ce(3), source=[(e(10*j, 10*j + 1), j = 1, 3)])
    call s(3, ce, 4)
    call s3(ce, 4)

    print *, "ok"
end program
