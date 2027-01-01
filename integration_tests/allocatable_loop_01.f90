module allocatable_loop_01_m
    implicit none
    type :: acc
        real(8) :: s = 0
    contains
        procedure :: add
        procedure, pass(self) :: add2
    end type
contains
    subroutine add(self, x)
        class(acc), intent(inout) :: self
        real(8), intent(in) :: x(:)
        self%s = self%s + sum(x)
    end subroutine
    subroutine add2(x, self, y)
        real(8), intent(in) :: x(:)
        class(acc), intent(inout) :: self
        real(8), intent(in) :: y(:)
        self%s = self%s + sum(x) - sum(y)
    end subroutine
    subroutine scale(x)
        real(8), intent(inout) :: x(*)
        x(1) = 2*x(1)
    end subroutine

    ! Allocated in a loop, with sizes that do and do not fit on the stack
    recursive function local(n, depth) result(r)
        integer, intent(in) :: n, depth
        real(8) :: r
        real(8), allocatable :: a(:), b(:, :)
        integer :: i, m
        r = 0
        do i = 1, n
            m = merge(i, 40*i, mod(i, 2) == 0)
            if (allocated(a)) error stop 1
            allocate(a(m))
            if (size(a) /= m) error stop 2
            a = i
            if (depth > 0) r = r + local(3, depth-1)
            if (any(a /= i)) error stop 3
            if (mod(i, 3) == 0) allocate(b(i, 0:i))
            if (allocated(b)) then
                b = 1
                r = r + sum(b)
                deallocate(b)
            end if
            r = r + sum(a)
            ! Return with the array allocated on the stack or on the heap
            if (i == n) return
            deallocate(a)
        end do
    end function

    ! Temporaries that the compiler allocates in a loop
    subroutine temporaries(x, idx, n, s)
        integer, intent(in) :: n, idx(:, :)
        real(8), intent(inout) :: x(:, :)
        real(8), intent(out) :: s
        type(acc) :: t
        integer :: i
        do i = 1, size(x, 1)
            call scale(x(i, 1:n))
            call t%add(x(i, idx(i, :)))
            call t%add2(x(i, idx(i, :)) + 1, x(i, idx(i, :)))
        end do
        s = t%s
    end subroutine
end module

program allocatable_loop_01
    use allocatable_loop_01_m
    implicit none
    real(8), allocatable :: x(:, :)
    integer, allocatable :: idx(:, :)
    real(8) :: s, e, r
    integer :: i, k, n, m
    do n = 1, 6
        r = 0
        do i = 1, n
            m = merge(i, 40*i, mod(i, 2) == 0)
            r = r + i*m
            if (mod(i, 3) == 0) r = r + i*(i+1)
        end do
        if (abs(local(n, 0) - r) > 1d-9) error stop 4
        if (abs(local(n, 1) - r - n*(40+4+360+12)) > 1d-9) error stop 5
    end do
    do n = 1, 200, 33
        allocate(x(4, n), idx(4, n))
        do k = 1, n
            x(:, k) = [(i + 10*k, i = 1, 4)]
            idx(:, k) = n + 1 - k
        end do
        e = sum(x) + sum(x(:, 1)) + 4*n
        call temporaries(x, idx, n, s)
        if (abs(s - e) > 1d-9) error stop 6
        deallocate(x, idx)
    end do
    print *, "ok"
end program
