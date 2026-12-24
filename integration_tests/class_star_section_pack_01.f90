module class_star_section_pack_01_mod
! A discontiguous polymorphic array passed to an explicit-shape dummy is
! passed through a contiguous copy with the dynamic type of the array, which
! is copied back unless the dummy is INTENT(IN). This is not an assignment: no
! component is copied and nothing is finalized.
implicit none
integer :: finalized = 0
type :: base
    integer :: i = 0
end type
type, extends(base) :: child
    real(8) :: r = 0
    integer, allocatable :: a(:)
end type
type :: holder
    class(*), allocatable :: w(:)
end type
type :: owner
    integer, pointer :: p => null()
    integer, allocatable :: a(:)
contains
    final :: release
end type
contains

    impure elemental subroutine release(x)
        type(owner), intent(inout) :: x
        finalized = finalized + 1
        if (associated(x%p)) deallocate(x%p)
    end subroutine

    subroutine read_owners(x, n, expected)
        integer, intent(in) :: n, expected(n)
        class(*), intent(in) :: x(n)
        integer :: k
        select type (x)
        type is (owner)
            do k = 1, n
                if (x(k)%p /= expected(k)) error stop 23
                if (any(x(k)%a /= [expected(k), k])) error stop 24
            end do
        class default
            error stop 25
        end select
    end subroutine

    subroutine change_owners(x, n)
        integer, intent(in) :: n
        class(*), intent(inout) :: x(n)
        integer :: k
        select type (x)
        type is (owner)
            do k = 1, n
                x(k)%p = x(k)%p + 100
                deallocate(x(k)%a)
                allocate(x(k)%a(2))
                x(k)%a = [x(k)%p, k]
            end do
        class default
            error stop 26
        end select
    end subroutine

    subroutine change_class_owners(x, n)
        integer, intent(in) :: n
        class(owner), intent(inout) :: x(n)
        integer :: k
        do k = 1, n
            x(k)%p = x(k)%p + 1000
        end do
    end subroutine

    subroutine test_finalizer()
        class(*), allocatable :: w(:)
        class(owner), allocatable :: v(:)
        integer :: k
        allocate(owner :: w(5))
        select type (w)
        type is (owner)
            do k = 1, 5
                allocate(w(k)%p, w(k)%a(2))
                w(k)%p = k
                w(k)%a = [k, (k + 1)/2]
            end do
        end select
        allocate(owner :: v(5))
        do k = 1, 5
            allocate(v(k)%p)
            v(k)%p = k
        end do
        finalized = 0
        call read_owners(w(1:5:2), 3, [1, 3, 5])
        call change_owners(w(1:5:2), 3)
        call read_owners(w(1:5:2), 3, [101, 103, 105])
        call change_class_owners(v(4:1:-3), 2)
        if (finalized /= 0) error stop 27
        do k = 1, 5
            if (v(k)%p /= merge(1000, 0, mod(k, 3) == 1) + k) error stop 28
            deallocate(v(k)%p)
        end do
        select type (w)
        type is (owner)
            do k = 1, 5
                if (w(k)%p /= merge(100, 0, mod(k, 2) == 1) + k) error stop 29
                deallocate(w(k)%p)
            end do
        end select
    end subroutine

    ! Checks all elements, then adds 100 to them.
    subroutine add(x, n, expected)
        integer, intent(in) :: n, expected(n)
        class(*), intent(inout) :: x(n)
        select type (x)
        type is (integer(1))
            if (any(x /= expected)) error stop 1
            x = x + 100_1
        type is (integer)
            if (any(x /= expected)) error stop 2
            x = x + 100
        type is (complex(8))
            if (any(x /= cmplx(expected, -expected, 8))) error stop 3
            x = x + 100
        class default
            error stop 4
        end select
    end subroutine

    subroutine check(x, n, expected)
        integer, intent(in) :: n, expected(n)
        class(*), intent(in) :: x(n)
        select type (x)
        type is (integer)
            if (any(x /= expected)) error stop 5
        class default
            error stop 6
        end select
    end subroutine

    subroutine add_matrix(x, n, m, expected)
        integer, intent(in) :: n, m, expected(n, m)
        class(*), intent(inout) :: x(n, m)
        select type (x)
        type is (integer)
            if (any(x /= expected)) error stop 7
            x = x + 100
        class default
            error stop 8
        end select
    end subroutine

    subroutine forward(x, expected)
        class(*), intent(inout) :: x(:)
        integer, intent(in) :: expected(:)
        call add(x, size(x), expected)
    end subroutine

    subroutine maybe(x, n, is_there)
        integer, intent(in) :: n
        class(*), intent(inout), optional :: x(n)
        logical, intent(in) :: is_there
        if (present(x) .neqv. is_there) error stop 9
        if (.not. present(x)) return
        select type (x)
        type is (integer)
            x = -x
        class default
            error stop 10
        end select
    end subroutine

    subroutine forward_maybe(x, is_there)
        class(*), intent(inout), optional :: x(:)
        logical, intent(in) :: is_there
        call maybe(x, 2, is_there)
    end subroutine

    ! Assumed-size dummies whose rank or leading extent is not that of the
    ! actual argument, passed on.
    subroutine forward_star(x, n, expected)
        class(*), intent(inout) :: x(2, *)
        integer, intent(in) :: n, expected(2, n)
        call add_matrix(x, 2, n, expected)
        call add_matrix(x(:, 1:2), 2, 2, expected(:, 1:2) + 100)
        call forward_star3(x, n/2, expected)
    end subroutine

    subroutine forward_star3(x, n, expected)
        class(*), intent(inout) :: x(2, 2, *)
        integer, intent(in) :: n, expected(2, 2, n)
        call add_matrix(x(:, :, 1), 2, 2, expected(:, :, 1) + 200)
    end subroutine

    subroutine test_assumed_size()
        integer :: a(8) = [1, 2, 3, 4, 5, 6, 7, 8]
        integer :: m(4, 2)
        class(*), allocatable :: w(:)
        m = reshape(a, [4, 2])
        call forward_star(a, 4, reshape(a, [2, 4]))
        if (any(a /= [301, 302, 303, 304, 105, 106, 107, 108])) error stop 30
        call forward_star(m, 4, reshape(m, [2, 4]))
        if (any(m(:, 1) /= [301, 302, 303, 304])) error stop 31
        if (any(m(:, 2) /= [105, 106, 107, 108])) error stop 32
        allocate(w(16), source=[1, 0, 2, 0, 3, 0, 4, 0, 5, 0, 6, 0, 7, 0, 8, 0])
        call forward_star(w(1:16:2), 4, reshape([1, 2, 3, 4, 5, 6, 7, 8], [2, 4]))
        call check(w, 16, [301, 0, 302, 0, 303, 0, 304, 0, 105, 0, 106, 0, 107, 0, 108, 0])
    end subroutine

    subroutine forward_size(x)
        class(*), intent(inout) :: x(:)
        call check_size(x, size(x))
    end subroutine

    subroutine check_size(x, n)
        integer, intent(in) :: n
        class(*), intent(inout) :: x(n)
        if (size(x) /= 3) error stop 21
    end subroutine

    integer function total(x, n)
        integer, intent(in) :: n
        class(*), intent(in) :: x(n)
        total = -1
        select type (x)
        type is (integer)
            total = sum(x)
        end select
    end function

    ! A CLASS(base) dummy.
    subroutine add_base(x, n, expected)
        integer, intent(in) :: n, expected(n)
        class(base), intent(inout) :: x(n)
        integer :: k
        do k = 1, n
            call add_base_element(x(k), k, expected(k))
        end do
    end subroutine

    subroutine add_base_element(x, k, expected)
        class(base), intent(inout) :: x
        integer, intent(in) :: k, expected
        select type (x)
        type is (child)
            if (x%i /= expected) error stop 11
            if (x%r /= 2*expected) error stop 12
            if (size(x%a) /= expected) error stop 13
            if (any(x%a /= expected)) error stop 14
            x%i = x%i + 100
            deallocate(x%a)
            allocate(x%a(1))
            x%a(1) = k
        class default
            error stop 15
        end select
    end subroutine

    subroutine test_base()
        class(base), allocatable :: u(:)
        integer :: k
        allocate(child :: u(5))
        select type (u)
        type is (child)
            do k = 1, 5
                u(k)%i = k
                u(k)%r = 2*k
                allocate(u(k)%a(k))
                u(k)%a = k
            end do
        end select
        call add_base(u(5:1:-2), 3, [5, 3, 1])
        call add_base(u(2:4:2), 2, [2, 4])
        select type (u)
        type is (child)
            if (any(u%i /= [101, 102, 103, 104, 105])) error stop 16
            if (any(u%r /= [2, 4, 6, 8, 10])) error stop 17
            if (u(5)%a(1) /= 1 .or. u(3)%a(1) /= 2 .or. u(1)%a(1) /= 3) error stop 18
            if (u(2)%a(1) /= 1 .or. u(4)%a(1) /= 2) error stop 19
        end select
    end subroutine

    subroutine test_unlimited()
        class(*), allocatable, target :: w(:)
        class(*), allocatable :: b(:), c(:), m(:, :)
        class(*), pointer :: p(:)
        type(holder) :: h
        character(2) :: s(5) = ["aa", "bb", "cc", "dd", "ee"]

        call maybe(w, 2, .false.)
        call forward_maybe(w, .false.)
        call forward_maybe(h%w, .false.)
        allocate(w(5), source=[1, 2, 3, 4, 5])
        call check(w(1:5:2), 3, [1, 3, 5])
        call add(w(1:5:2), 3, [1, 3, 5])
        call check(w, 5, [101, 2, 103, 4, 105])
        call add(w(4:1:-2), 2, [4, 2])
        call check(w, 5, [101, 102, 103, 104, 105])
        ! Contiguous: no copy.
        call add(w(2:3), 2, [102, 103])
        call check(w, 5, [101, 202, 203, 104, 105])
        ! Zero size.
        call add(w(3:1:2), 0, [integer ::])
        call forward(w(1:4:3), [101, 104])
        call check(w, 5, [201, 202, 203, 204, 105])
        if (total(w(5:1:-2), 3) /= 105 + 203 + 201) error stop 20

        p => w(2:4:2)
        call add(p, 2, [202, 204])
        p => w
        call add(p(5:1:-4), 2, [105, 201])
        call add(p(1:2), 2, [301, 302])
        call check(w, 5, [401, 402, 203, 304, 205])

        nullify(p)
        call maybe(p, 2, .false.)
        call forward_maybe(p, .false.)
        call maybe(n=2, is_there=.false.)
        call forward_maybe(is_there=.false.)
        call maybe(w(1:3:2), 2, .true.)
        call forward_maybe(w(2:4:2), .true.)
        call check(w, 5, [-401, -402, -203, -304, 205])

        allocate(b(4), source=[1_1, 2_1, 3_1, 4_1])
        call add(b(1:4:2), 2, [1, 3])
        call add(b(4:1:-2), 2, [4, 2])
        call add(b(1:0), 0, [integer ::])
        allocate(c(4), source=[(1d0, -1d0), (2d0, -2d0), (3d0, -3d0), (4d0, -4d0)])
        call add(c(4:1:-3), 2, [4, 1])
        call add(c(2:3), 2, [2, 3])

        ! A character array is not copied.
        call forward_size(s(1:5:2))
        if (any(s /= ["aa", "bb", "cc", "dd", "ee"])) error stop 22

        allocate(m(2, 3), source=reshape([1, 2, 3, 4, 5, 6], [2, 3]))
        call add(m(2, :), 3, [2, 4, 6])
        call add_matrix(m(2:1:-1, 1:3:2), 2, 2, reshape([102, 1, 106, 5], [2, 2]))
        call add_matrix(m, 2, 3, reshape([101, 202, 3, 104, 105, 206], [2, 3]))

        allocate(h%w(3), source=[7, 8, 9])
        call add(h%w(1:3:2), 2, [7, 9])
        call check(h%w, 3, [107, 8, 109])
    end subroutine
end module

program class_star_section_pack_01
use class_star_section_pack_01_mod
implicit none
call test_unlimited()
call test_base()
call test_finalizer()
call test_assumed_size()
print *, "ok"
end program
