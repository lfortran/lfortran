! An element of an explicit-shape or assumed-size class(*) array is passed on, or
! is the selector of SELECT TYPE: it has the dynamic type of the array (#11895).
module class_star_explicit_shape_02_mod
    implicit none

    type :: point
        integer :: x = 0
        real(8) :: y = 0
    end type

    type, extends(point) :: point3
        integer :: z = 0
    end type

contains

    ! The callee uses no element itself, so an actual argument of any shape is right.
    integer function kind_of(x, n)
        class(*), intent(in) :: x(2, *)
        integer, intent(in) :: n
        kind_of = 0
        if (n < 0) return
        select type (x)
        type is (integer)
            kind_of = 10*size(x, 1) + n
        type is (real(8))
            kind_of = 1000 + ubound(x, 1)
        end select
    end function

    subroutine set(item, k)
        class(*), intent(inout) :: item
        integer, intent(in) :: k
        select type (item)
        type is (integer)
            item = 10*k
        type is (real(8))
            item = k + 0.5d0
        type is (complex)
            item = cmplx(k, -k)
        type is (point)
            item%x = k
            item%y = -k
        type is (point3)
            item%x = k
            item%z = 7*k
        class default
            error stop "set"
        end select
    end subroutine

    integer function code(item)
        class(*), intent(in) :: item
        code = -1
        select type (item)
        type is (integer)
            code = item
        type is (real(8))
            code = nint(2*item)
        class is (point)
            code = item%x
        end select
    end function

    ! Explicit shape
    subroutine fill(items, n)
        integer, intent(in) :: n
        class(*), intent(inout) :: items(n)
        integer :: i
        do i = 1, n
            call set(items(i), i)
        end do
    end subroutine

    ! Explicit shape of rank 2 with lower bounds
    subroutine fill2(items, n, m)
        integer, intent(in) :: n, m
        class(*), intent(inout) :: items(0:n - 1, 2:m + 1)
        integer :: i, j
        do j = 2, m + 1
            do i = 0, n - 1
                call set(items(i, j), i + 100*j)
            end do
        end do
    end subroutine

    ! Assumed size
    integer function total(items, n)
        class(*), intent(in) :: items(*)
        integer, intent(in) :: n
        integer :: i
        total = 0
        do i = 1, n
            total = total + code(items(i))
        end do
    end function

    ! An element as the selector
    integer function count_type(items, n)
        integer, intent(in) :: n
        class(*), intent(in) :: items(n)
        integer :: i
        count_type = 0
        do i = 1, n
            select type (item => items(i))
            type is (integer)
                count_type = count_type + item
            class is (point)
                count_type = count_type + 1000*item%x
            end select
        end do
    end function

    ! Fixed bounds
    subroutine first_and_last(items, a, b)
        class(*), intent(in) :: items(3)
        integer, intent(out) :: a, b
        a = code(items(1))
        b = code(items(3))
    end subroutine

end module

program class_star_explicit_shape_02
    use class_star_explicit_shape_02_mod
    implicit none
    integer :: i(5), m(3, 2), a, b
    real(8) :: r(4)
    complex :: c(2)
    type(point) :: p(3)
    type(point3) :: q(3)
    class(*), allocatable :: w(:)

    i = 0
    call fill(i, 4)
    if (any(i /= [10, 20, 30, 40, 0])) error stop 1
    call fill(r, 4)
    if (any(abs(r - [1.5d0, 2.5d0, 3.5d0, 4.5d0]) > 1d-12)) error stop 3
    call fill(c, 2)
    if (any(abs(c - [(1., -1.), (2., -2.)]) > 1e-6)) error stop 5
    call fill(p, 3)
    if (any(p%x /= [1, 2, 3]) .or. any(p%y /= [-1, -2, -3])) error stop 6
    call fill(q, 3)
    if (any(q%x /= [1, 2, 3]) .or. any(q%z /= [7, 14, 21])) error stop 7

    call fill2(m, 3, 2)
    if (any(m /= 10*reshape([200, 201, 202, 300, 301, 302], [3, 2]))) error stop 8

    if (total(i, 5) /= 100) error stop 9
    if (total(q, 3) /= 6) error stop 10
    if (count_type(i, 5) /= 100) error stop 11
    if (count_type(q, 2) /= 3000) error stop 12
    call first_and_last(r, a, b)
    if (a /= 3 .or. b /= 7) error stop 13

    allocate(w(3), source=[4, 5, 6])
    if (total(w, 3) /= 15) error stop 14
    call fill(w, 2)
    if (total(w, 3) /= 36) error stop 15

    if (kind_of(m, 1) /= 21) error stop 16
    if (kind_of(i, 2) /= 22) error stop 17
    if (kind_of(i(2:4), 4) /= 24) error stop 18
    if (kind_of(r, 5) /= 1002) error stop 19
    print *, "ok"
end program class_star_explicit_shape_02
