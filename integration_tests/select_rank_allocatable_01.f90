! An allocatable or pointer assumed-rank selector keeps its attribute
! inside a `rank (N)` block, so it can be passed to an allocatable or
! pointer dummy argument, which may reallocate it.
module select_rank_allocatable_01_m
    implicit none
    type :: box
        integer :: n = 0
    contains
        procedure :: put
    end type
    interface grow
        module procedure grow_i, grow_r
    end interface
contains
    subroutine put(self, b)
        class(box), intent(in) :: self
        integer, allocatable, intent(inout) :: b(:, :)
        if (allocated(b)) deallocate(b)
        allocate(b(2, 2))
        b = self%n
    end subroutine

    subroutine grow_i(b)
        integer, allocatable, intent(inout) :: b(:)
        integer, allocatable :: t(:)
        allocate(t(size(b) + 1))
        t(1:size(b)) = b
        t(size(b) + 1) = 100
        call move_alloc(t, b)
    end subroutine

    subroutine grow_r(b)
        real, allocatable, intent(inout) :: b(:)
        if (allocated(b)) deallocate(b)
        allocate(b(1))
        b = 2.5
    end subroutine
    subroutine realloc_1(b)
        integer, allocatable, intent(inout) :: b(:)
        if (allocated(b)) deallocate(b)
        allocate(b(4))
        b = 9
    end subroutine

    subroutine alloc_out(b)
        real(8), allocatable, intent(out) :: b(:, :)
        if (allocated(b)) error stop 10
        allocate(b(2, 5))
        b = 1.5d0
    end subroutine

    integer function count_2(b) result(n)
        integer, allocatable, intent(in) :: b(:, :)
        n = -1
        if (allocated(b)) n = size(b)
    end function

    subroutine point_1(b)
        integer, pointer, intent(inout) :: b(:)
        allocate(b(3))
        b = 7
    end subroutine

    subroutine point_any(b)
        integer, pointer, intent(in) :: b(..)
        if (rank(b) /= 1) error stop 30
        select rank (b)
        rank (1)
            if (size(b) /= 3) error stop 31
            if (any(b /= 7)) error stop 32
        rank default
            error stop 33
        end select
    end subroutine

    subroutine realloc_any(b)
        integer, allocatable, intent(inout) :: b(..)
        select rank (b)
        rank (1)
            if (allocated(b)) deallocate(b)
            allocate(b(6))
            b = 5
        end select
    end subroutine

    subroutine s(a)
        integer, allocatable, intent(inout) :: a(..)
        select rank (a)
        rank (1)
            call realloc_1(a)
        end select
    end subroutine

    subroutine s_out(a)
        real(8), allocatable, intent(inout) :: a(..)
        select rank (a)
        rank (2)
            call alloc_out(a)
        end select
    end subroutine

    integer function f(a) result(n)
        integer, allocatable, intent(in) :: a(..)
        n = 0
        select rank (a)
        rank (2)
            n = count_2(a)
        end select
    end function

    subroutine s_ptr(a)
        integer, pointer, intent(inout) :: a(..)
        select rank (a)
        rank (1)
            call point_1(a)
            call point_any(a)
        end select
    end subroutine

    subroutine s_any(a)
        integer, allocatable, intent(inout) :: a(..)
        select rank (a)
        rank (1)
            call realloc_any(a)
        end select
    end subroutine

    subroutine s_grow(a, o)
        integer, allocatable, intent(inout) :: a(..)
        type(box), intent(in) :: o
        select rank (a)
        rank (1)
            call grow(a)
            if (size(a) /= 3) error stop 20
            if (a(3) /= 100) error stop 21
        rank (2)
            call o%put(a)
        end select
    end subroutine

    subroutine s_kw(a, n)
        integer, allocatable, intent(inout) :: a(..)
        integer, intent(out) :: n
        n = 0
        select rank (a)
        rank (1)
            call realloc_1(b=a)
        rank (2)
            n = count_2(b=a)
        end select
    end subroutine
end module

program select_rank_allocatable_01
    use select_rank_allocatable_01_m
    implicit none
    integer, allocatable :: x(:), y(:, :)
    real(8), allocatable :: r(:, :)
    integer, pointer :: p(:)
    type(box) :: o
    integer :: n

    allocate(x(2))
    call s(x)
    if (size(x) /= 4) error stop 1
    if (any(x /= 9)) error stop 2

    deallocate(x)
    call s(x)
    if (size(x) /= 4) error stop 3

    allocate(r(7, 7))
    call s_out(r)
    if (any(shape(r) /= [2, 5])) error stop 4
    if (any(r /= 1.5d0)) error stop 5

    if (f(y) /= -1) error stop 6
    allocate(y(2, 3))
    if (f(y) /= 6) error stop 7

    nullify(p)
    call s_ptr(p)
    if (.not. associated(p)) error stop 8
    if (size(p) /= 3) error stop 9
    if (any(p /= 7)) error stop 11
    deallocate(p)

    call s_any(x)
    if (size(x) /= 6) error stop 12
    if (any(x /= 5)) error stop 13

    call s_kw(x, n)
    if (size(x) /= 4) error stop 14
    if (any(x /= 9)) error stop 18

    deallocate(x)
    allocate(x(2))
    x = [1, 2]
    call s_grow(x, o)
    if (any(x /= [1, 2, 100])) error stop 15
    o%n = 8
    call s_grow(y, o)
    if (any(shape(y) /= [2, 2])) error stop 16
    if (any(y /= 8)) error stop 17
    call s_kw(y, n)
    if (n /= 4) error stop 19

    print *, "ok"
end program
