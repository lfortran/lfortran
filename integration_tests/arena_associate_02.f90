module arena_associate_02_mod
    ! Local arrays and allocatables used in nested ASSOCIATE, BLOCK and
    ! SELECT TYPE constructs, below and above the size of a stack buffer
    implicit none
    type :: base
        integer, allocatable :: d(:)
    end type
    type, extends(base) :: child
    end type
contains
    function filled(n) result(r)
        integer, intent(in) :: n
        integer :: r(n)
        r = n
    end function

    subroutine check(a, expected)
        integer, intent(in) :: a(:), expected
        if (any(a /= expected)) error stop 1
    end subroutine

    ! A temporary in the construct is allocated after the selector
    subroutine temporary(n)
        integer, intent(in) :: n
        integer :: k
        associate (z => filled(n))
            k = z(1) - 1
            call check(z(1:k) + 1, n + 1)
        end associate
    end subroutine

    ! An allocatable that is allocated after the selector
    subroutine allocated_after_selector(n)
        integer, intent(in) :: n
        integer, allocatable :: a(:)
        associate (z => filled(n))
            allocate (a(z(1)))
            a = z
            call check(a, n)
            deallocate (a)
        end associate
    end subroutine

    subroutine nested(n)
        integer, intent(in) :: n
        integer, allocatable :: a(:)
        block
            integer :: w(n)
            w = 1
            associate (z => filled(n))
                allocate (a(n))
                a = z + w
                call check(a, n + 1)
                deallocate (a)
            end associate
            call check(w, 1)
        end block
    end subroutine

    subroutine caller(n)
        integer, intent(in) :: n
        integer :: x(n), i
        x = 7
        do i = 1, 3
            call temporary(n)
            call allocated_after_selector(n)
            call nested(n)
        end do
        call check(x, 7)
    end subroutine

    subroutine moved_in_block(n, r)
        integer, intent(in) :: n
        integer, allocatable, intent(out) :: r(:)
        integer, allocatable :: a(:)
        integer :: i
        do i = 1, 1
            allocate (a(n))
            a = 3
            block
                block
                    call move_alloc(a, r)
                end block
            end block
        end do
    end subroutine

    subroutine moved_in_select_type(n, o)
        integer, intent(in) :: n
        class(base), intent(inout) :: o
        integer, allocatable :: a(:)
        allocate (a(n))
        a = 5
        associate (m => n)
            select type (o)
            type is (child)
                if (m > 0) call move_alloc(a, o%d)
            end select
        end associate
    end subroutine

    subroutine used_after_construct(n)
        integer, intent(in) :: n
        integer, allocatable :: a(:)
        integer :: s
        associate (z => filled(n))
            allocate (a(n))
            a = z
        end associate
        associate (m => n)
            block
                integer :: w(n)
                w = 0
                s = sum(a) + sum(w)
                if (s /= m*n) error stop 2
            end block
        end associate
        deallocate (a)
    end subroutine
end module

program arena_associate_02
    use arena_associate_02_mod
    implicit none
    integer, parameter :: sizes(3) = [4, 200, 3000]
    integer, allocatable :: r(:)
    type(child) :: o
    integer :: i, k
    do i = 1, 200
        do k = 1, size(sizes)
            call caller(sizes(k))
            call moved_in_block(sizes(k), r)
            call moved_in_select_type(sizes(k), o)
            call used_after_construct(sizes(k))
            call check(r, 3)
            if (size(r) /= sizes(k)) error stop 3
            call check(o%d, 5)
            if (size(o%d) /= sizes(k)) error stop 4
        end do
    end do
end program
