module assumed_rank_lower_bounds_01_m
    ! The lower bounds of an assumed-rank dummy argument that is not a pointer
    ! or allocatable are 1, whatever those of the actual argument are
    implicit none
contains
    subroutine bounds(a, l, u)
        integer, intent(in) :: a(..)
        integer, intent(out) :: l(:), u(:)
        l = lbound(a)
        u = ubound(a)
        if (lbound(a, 1) /= l(1) .or. ubound(a, 1) /= u(1)) error stop 1
        if (size(a) /= product(u)) error stop 2
    end subroutine

    subroutine change(a, first, total)
        integer, intent(inout) :: a(..)
        integer, intent(in) :: first, total
        integer :: i, j
        select rank (a)
        rank (0)
            if (a /= first) error stop 3
            a = -a
        rank (1)
            if (lbound(a, 1) /= 1 .or. a(1) /= first) error stop 4
            if (sum([(a(i), i=1, size(a))]) /= total) error stop 5
            if (a(maxloc(a, 1)) /= maxval(a)) error stop 6
            a(1) = -a(1)
        rank (2)
            if (any(lbound(a) /= 1) .or. a(1, 1) /= first) error stop 7
            if (sum([((a(i, j), i=1, size(a, 1)), j=1, size(a, 2))]) /= total) error stop 8
            a(1, 1) = -a(1, 1)
        rank default
            error stop 9
        end select
    end subroutine

    integer function optional_lbound(a) result(l)
        real, intent(in), optional :: a(..)
        l = -100
        if (.not. present(a)) return
        select rank (a)
        rank (1)
            l = lbound(a, 1)
        end select
    end function

    subroutine allocatable_bounds(a, l)
        integer, intent(in), allocatable :: a(..)
        integer, intent(in) :: l(:)
        if (any(lbound(a) /= l)) error stop 10
    end subroutine

    subroutine text(a, first)
        character(*), intent(in) :: a(..)
        character(*), intent(in) :: first
        select rank (a)
        rank (1)
            if (lbound(a, 1) /= 1 .or. a(1) /= first) error stop 11
        rank default
            error stop 12
        end select
    end subroutine
end module

program assumed_rank_lower_bounds_01
    use assumed_rank_lower_bounds_01_m
    implicit none
    integer, allocatable :: m(:, :), v(:)
    integer, pointer :: p(:)
    integer, target :: f(3:4, -1:1)
    integer :: l(2), u(2), s
    real :: x(5:6)
    character(3) :: c(0:1)
    allocate(m(2:6, 7:13), v(-1:2))
    m = 1
    f = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    v = [1, 2, 3, 4]
    call bounds(m, l, u)
    if (any(l /= 1) .or. any(u /= [5, 7])) error stop 20
    call bounds(f, l, u)
    if (any(l /= 1) .or. any(u /= [2, 3])) error stop 21
    call bounds(m(3:4, 8:12:2), l, u)
    if (any(l /= 1) .or. any(u /= [2, 3])) error stop 22
    call allocatable_bounds(m, [2, 7])
    if (any(lbound(m) /= [2, 7])) error stop 23

    call change(v, 1, 10)
    if (v(-1) /= -1) error stop 24
    call change(v, -1, 8)
    if (any(v /= [1, 2, 3, 4])) error stop 25
    call change(v(0:2:2), 2, 6)
    if (any(v /= [1, -2, 3, 4])) error stop 26
    call change(f, 1, 21)
    if (f(3, -1) /= -1) error stop 27
    p(-3:) => f(4, :)
    call change(p, 2, 12)
    if (f(4, -1) /= -2 .or. lbound(p, 1) /= -3) error stop 28
    s = 7
    call change(s, 7, 7)
    if (s /= -7) error stop 29

    x = 0
    if (optional_lbound() /= -100) error stop 30
    if (optional_lbound(x) /= 1) error stop 31
    c = ["abc", "def"]
    call text(c, "abc")
    print *, "ok"
end program
