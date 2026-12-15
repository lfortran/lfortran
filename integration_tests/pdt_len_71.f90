! Polymorphic array dummies of a len-parameterized type: assumed-shape,
! explicit-shape, assumed-size, assumed-rank with SELECT RANK, and an
! allocatable class(t(:)) array allocated in the callee with a type-spec of
! an extension; the len values come from the actual (15.5.2.5, 11.1.10).
module pdt_len_71_m
    implicit none
    type :: t(n)
        integer, len :: n
        integer :: a(n)
    end type
    type, extends(t) :: u
        integer :: extra = 99
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    integer function shape_sum(x)
        class(t(*)), intent(in) :: x(:)
        integer :: i
        shape_sum = 0
        do i = 1, size(x)
            shape_sum = shape_sum + sum(x(i)%a)
        end do
        shape_sum = shape_sum + 1000*x%n
    end function
    integer function explicit_sum(x, m)
        integer, intent(in) :: m
        class(t(*)), intent(in) :: x(m)
        explicit_sum = sum(x(m)%a) + 1000*x%n
    end function
    integer function size_sum(x)
        class(t(*)), intent(in) :: x(*)
        size_sum = sum(x(2)%a) + 1000*x%n
    end function
    integer function rank_sum(x)
        class(t(*)), intent(in) :: x(..)
        select rank (x)
        rank (1)
            rank_sum = 1*1000 + size(x) + 100*x%n
        rank (2)
            rank_sum = 2*1000 + size(x) + 100*x%n
        rank default
            rank_sum = -1
        end select
    end function
    subroutine make(x, n, m)
        class(t(:)), allocatable, intent(out) :: x(:)
        integer, intent(in) :: n, m
        allocate(u(n) :: x(m))
    end subroutine
    subroutine run(n)
        integer, intent(in) :: n
        type(t(n)) :: arr(3), mat(2, 2)
        class(t(:)), allocatable :: made(:)
        integer :: i
        do i = 1, 3
            arr(i)%a = i
        end do
        if (shape_sum(arr) /= 6*n + 1000*n) error stop "assumed-shape runtime"
        if (explicit_sum(arr, 3) /= 3*n + 1000*n) error stop "explicit-shape runtime"
        if (size_sum(arr) /= 2*n + 1000*n) error stop "assumed-size runtime"
        if (rank_sum(arr) /= 1003 + 100*n) error stop "assumed-rank 1"
        if (rank_sum(mat) /= 2004 + 100*n) error stop "assumed-rank 2"
        call make(made, n + 1, 4)
        if (size(made) /= 4 .or. made%n /= n + 1) error stop "allocated in callee"
        if (size(made(4)%a) /= n + 1) error stop "callee component size"
        select type (made)
        type is (u(*))
            if (any(made%extra /= 99)) error stop "dynamic type of made"
        class default
            error stop "made dynamic type"
        end select
    end subroutine
end module

program pdt_len_71
    use pdt_len_71_m
    implicit none
    call run(rt(2))
    call run(rt(5))
    print *, "ok"
end program
