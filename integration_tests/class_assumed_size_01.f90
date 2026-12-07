! Passing arrays of concrete or polymorphic derived types (including rank-2
! actuals, assumed-shape polymorphic dummies, and extended types) to
! polymorphic assumed-size dummies `class(t) :: x(*)` and `class(t) :: y(2, *)`
! via sequence association (F2018 15.5.2.11), including dynamic dispatch and
! `select type` on both elements and the whole assumed-size array.
module class_assumed_size_01_mod
    implicit none

    type :: t
        integer :: v = 0
    contains
        procedure :: val => t_val
    end type

    type, extends(t) :: e
        integer :: w = 0
    contains
        procedure :: val => e_val
    end type

    type, extends(e) :: e2
        integer :: u = 0
    contains
        procedure :: val => e2_val
    end type

contains

    integer function t_val(self) result(r)
        class(t), intent(in) :: self
        r = self%v
    end function

    integer function e_val(self) result(r)
        class(e), intent(in) :: self
        r = self%v + self%w
    end function

    integer function e2_val(self) result(r)
        class(e2), intent(in) :: self
        r = self%v + self%w + self%u
    end function

    integer function get_kth(x, k) result(r)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: k
        r = x(k)%v
    end function

    integer function get_kth_val(x, k) result(r)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: k
        r = x(k)%val()
    end function

    integer function get_2d(y, i, j) result(r)
        class(t), intent(in) :: y(2, *)
        integer, intent(in) :: i, j
        r = y(i, j)%v
    end function

    ! Case B from #19949: forward an assumed-shape class(t) dummy to class(t) :: x(*)
    integer function forward_2d(x, k) result(r)
        class(t), intent(in) :: x(:, :)
        integer, intent(in) :: k
        r = get_kth(x, k)
    end function

    integer function forward_2d_val(x, k) result(r)
        class(t), intent(in) :: x(:, :)
        integer, intent(in) :: k
        r = get_kth_val(x, k)
    end function

    integer function concrete_e_kth(z, k) result(r)
        type(e), intent(in) :: z(*)
        integer, intent(in) :: k
        r = z(k)%v + z(k)%w
    end function

    integer function class_e_kth(z, k) result(r)
        class(e), intent(in) :: z(*)
        integer, intent(in) :: k
        r = z(k)%val()
    end function

    ! select type (b => x) on whole assumed-size class(t) dummy
    integer function select_whole_assoc(x, k) result(r)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: k
        select type (b => x)
        type is (e)
            r = b(k)%v + b(k)%w + concrete_e_kth(b, k)
        type is (t)
            r = b(k)%v
        class default
            r = -1
        end select
    end function

    ! select type (x) without associate name, using class is + nested select type
    integer function select_whole_no_assoc(x, k) result(r)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: k
        select type (x)
        class is (e)
            select type (c => x)
            type is (e2)
                r = c(k)%v + c(k)%w + c(k)%u
            class default
                r = x(k)%v + x(k)%w + class_e_kth(x, k)
            end select
        class default
            r = x(k)%v
        end select
    end function

    ! select type on 2D assumed-size class(t) :: y(2, *)
    integer function select_2d_assoc(y, i, j) result(r)
        class(t), intent(in) :: y(2, *)
        integer, intent(in) :: i, j
        select type (b => y)
        type is (e)
            r = b(i, j)%v + b(i, j)%w
        class is (e)
            r = b(i, j)%val()
        type is (t)
            r = b(i, j)%v
        class default
            r = -1
        end select
    end function

    integer function explicit_e(z, n) result(r)
        integer, intent(in) :: n
        type(e), intent(in) :: z(n)
        r = z(n)%v + z(n)%w
    end function

    integer function assumed_shape_e(z) result(r)
        type(e), intent(in) :: z(:)
        r = z(size(z))%v + z(size(z))%w
    end function

    ! Forward select type associate view to explicit-shape dummy
    integer function select_explicit_pass(x, n) result(r)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: n
        select type (b => x)
        type is (e)
            r = explicit_e(b, n)
        class default
            r = -1
        end select
    end function

    ! Pass array section of select type associate view to assumed-shape dummy
    integer function select_section_pass(x, n) result(r)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: n
        select type (b => x)
        type is (e)
            r = assumed_shape_e(b(1:n))
        class default
            r = -1
        end select
    end function

    ! select type on a single element x(k)
    integer function select_elem(x, k) result(r)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: k
        select type (el => x(k))
        type is (e)
            r = el%v + el%w
        type is (e2)
            r = el%v + el%w + el%u
        type is (t)
            r = el%v
        class default
            r = -1
        end select
    end function

end module class_assumed_size_01_mod

program class_assumed_size_01
    use class_assumed_size_01_mod
    implicit none

    type(t) :: a(2, 2), f(4)
    type(e) :: b(2, 2), g(4)
    type(e2) :: h(2, 2)
    type(t), allocatable :: c(:, :)
    class(t), allocatable :: d(:, :)
    integer :: i

    ! Case A: rank-2 concrete base type -> class(t) :: x(*)
    a = reshape([(t(i), i = 1, 4)], [2, 2])
    if (get_kth(a, 1) /= 1) error stop 1
    if (get_kth(a, 2) /= 2) error stop 2
    if (get_kth(a, 3) /= 3) error stop 3
    if (get_kth(a, 4) /= 4) error stop 4
    if (get_kth_val(a, 4) /= 4) error stop 5

    ! Rank-2 extended type + dynamic dispatch
    b = reshape([(e(10 * i, 100 * i), i = 1, 4)], [2, 2])
    if (get_kth(b, 1) /= 10) error stop 6
    if (get_kth(b, 4) /= 40) error stop 7
    if (get_kth_val(b, 1) /= 110) error stop 8
    if (get_kth_val(b, 4) /= 440) error stop 9

    ! Allocatable concrete rank-2
    allocate(c(2, 2))
    c = reshape([(t(20 + i), i = 1, 4)], [2, 2])
    if (get_kth(c, 4) /= 24) error stop 10

    ! Allocatable polymorphic rank-2
    allocate(e :: d(2, 2))
    select type (d)
    type is (e)
        d(1, 1) = e(31, 301)
        d(2, 1) = e(32, 302)
        d(1, 2) = e(33, 303)
        d(2, 2) = e(34, 304)
    class default
        error stop 11
    end select
    if (get_kth(d, 4) /= 34) error stop 12
    if (get_kth_val(d, 4) /= 338) error stop 13

    ! Case B: assumed-shape class(t) :: x(:, :) forwarded to class(t) :: x(*)
    if (forward_2d(a, 4) /= 4) error stop 14
    if (forward_2d(b, 4) /= 40) error stop 15
    if (forward_2d(d, 4) /= 34) error stop 16
    if (forward_2d_val(a, 3) /= 3) error stop 17
    if (forward_2d_val(b, 3) /= 330) error stop 18
    if (forward_2d_val(d, 3) /= 336) error stop 19

    ! 1D actual -> 2D assumed-size y(2, *)
    f = [(t(40 + i), i = 1, 4)]
    if (get_2d(f, 2, 2) /= 44) error stop 20

    ! select type on whole assumed-size array (with & without associate name)
    if (select_whole_assoc(a, 4) /= 4) error stop 21
    if (select_whole_assoc(b, 4) /= 880) error stop 22
    if (select_whole_assoc(d, 2) /= 668) error stop 23

    h = reshape([(e2(i, 10 * i, 100 * i), i = 1, 4)], [2, 2])
    if (select_whole_assoc(h, 4) /= -1) error stop 24
    if (select_whole_no_assoc(a, 3) /= 3) error stop 25
    if (select_whole_no_assoc(b, 3) /= 660) error stop 26
    if (select_whole_no_assoc(h, 4) /= 444) error stop 27

    ! select type on 2D assumed-size y(2, *) with 1D and 2D actuals
    g = [(e(5 * i, 50 * i), i = 1, 4)]
    if (select_2d_assoc(f, 2, 2) /= 44) error stop 28
    if (select_2d_assoc(g, 2, 2) /= 220) error stop 29
    if (select_2d_assoc(b, 2, 2) /= 440) error stop 30
    if (select_2d_assoc(h, 2, 2) /= 444) error stop 31

    ! select type on single element x(k)
    if (select_elem(a, 2) /= 2) error stop 32
    if (select_elem(b, 2) /= 220) error stop 33
    if (select_elem(h, 2) /= 222) error stop 34

    ! Forwarding select type associate view to explicit-shape and via array section
    if (select_explicit_pass(b, 4) /= 440) error stop 35
    if (select_explicit_pass(g, 3) /= 165) error stop 36
    if (select_explicit_pass(a, 4) /= -1) error stop 37
    if (select_section_pass(b, 4) /= 440) error stop 38
    if (select_section_pass(g, 3) /= 165) error stop 39
    if (select_section_pass(a, 4) /= -1) error stop 40

    print *, "ok"
end program class_assumed_size_01
