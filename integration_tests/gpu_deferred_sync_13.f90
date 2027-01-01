! An internal procedure that names no variable of its hosts returns with its
! launches pending, as a module procedure does, and the host waits only where
! it next needs what they wrote (lfortran/lfortran#18020), also when it
! references an internal function in an expression. One that reads a
! variable of its host, and one called through a dummy procedure, wait before
! they return. So do those of a host with a COMMON array, which they may name
! or declare, also as a function referenced in an expression, and those of a
! host with a saved variable, which they reach by calling the host again.
module gpu_deferred_sync_13_mod
implicit none
contains
recursive subroutine reenter(a, depth, r)
    real, intent(inout) :: a(:)
    integer, intent(in) :: depth
    real, intent(out) :: r
    real, save :: sv(10)
    integer :: i
    if (depth > 0) then
        r = sv(1)
        return
    end if
    do concurrent (i = 1:10)
        sv(i) = i
    end do
    call again(a)
    r = a(1)
contains
    subroutine again(x)
        real, intent(inout) :: x(:)
        real :: t
        integer :: j
        call reenter(x, 1, t)
        do concurrent (j = 1:size(x))
            x(j) = t
        end do
    end subroutine
end subroutine
subroutine common_cases()
    real :: cb(1000), v(1000), e
    common /gpu_deferred_sync_13_blk/ cb
    integer :: i
    do concurrent (i = 1:1000)
        cb(i) = i
    end do
    call from_common(v)
    if (any(v /= 1)) error stop "COMMON named by the internal procedure"
    do concurrent (i = 1:1000)
        cb(i) = 2*i
    end do
    call from_block(v)
    if (any(v /= 2)) error stop "COMMON declared by the internal procedure"
    do concurrent (i = 1:1000)
        cb(i) = 3*i
    end do
    e = 1 + from_common_f(v)
    if (e /= 4 .or. any(v /= 3)) error stop "COMMON read in an expression"
contains
    subroutine from_common(x)
        real, intent(inout) :: x(:)
        real :: c1
        integer :: i
        c1 = cb(1)
        do concurrent (i = 1:size(x))
            x(i) = c1
        end do
    end subroutine
    subroutine from_block(x)
        real, intent(inout) :: x(:)
        real :: cd(1000), c1
        common /gpu_deferred_sync_13_blk/ cd
        integer :: i
        c1 = cd(1)
        do concurrent (i = 1:size(x))
            x(i) = c1
        end do
    end subroutine
    real function from_common_f(x)
        real, intent(inout) :: x(:)
        real :: c1
        integer :: i
        c1 = cb(1)
        do concurrent (i = 1:size(x))
            x(i) = c1
        end do
        from_common_f = c1
    end function
end subroutine
subroutine run_steps(a, m)
    real, intent(inout) :: a(:)
    integer, intent(in) :: m
    integer :: k
    do k = 1, m
        call step(a)
    end do
contains
    subroutine step(x)
        real, intent(inout) :: x(:)
        integer :: i
        do concurrent (i = 1:size(x))
            x(i) = 2*x(i)
        end do
    end subroutine
end subroutine
end module

program gpu_deferred_sync_13
use gpu_deferred_sync_13_mod, only: run_steps, reenter, common_cases
implicit none
abstract interface
    subroutine update(a)
        real, intent(inout) :: a(:)
    end subroutine
end interface
integer, parameter :: n = 1000
real :: b(n), y(n), z(n), w(n), s, v(10), r
integer :: it, k
b = 1
y = 0
z = 0
w = 1
s = 2
do it = 1, 10
    call add_int(n, b, y)
end do
if (any(y /= 10)) error stop "add_int"
do it = 1, 3
    call add_int(n, b, z)
    z(1) = z(1) + 1
end do
if (z(1) /= 6 .or. any(z(2:) /= 3)) error stop "host access between calls"
call add_host(z)
if (z(1) /= 8 .or. any(z(2:) /= 5)) error stop "add_host"
call twice(add_one, y)
if (any(y /= 12)) error stop "dummy procedure"
k = rescale(y, 0.5)
if (k /= n .or. any(y /= 6)) error stop "rescale"
call add_one(y)
k = 1 + rescale(y, 2.0)
if (k /= n + 1 .or. any(y /= 14)) error stop "rescale in an expression"
call run_steps(w, 3)
if (any(w /= 8)) error stop "run_steps"
call common_cases()
v = 0
call reenter(v, 0, r)
if (r /= 1 .or. any(v /= 1)) error stop "saved variable of the host"
print *, y(1), z(1), z(2), w(1)
contains
subroutine add_int(n, b, y)
    integer, intent(in) :: n
    real, intent(in) :: b(n)
    real, intent(inout) :: y(n)
    integer :: i
    do concurrent (i = 1:n)
        y(i) = y(i) + b(i)
    end do
end subroutine
subroutine add_host(a)
    real, intent(inout) :: a(:)
    integer :: i
    do concurrent (i = 1:size(a))
        a(i) = a(i) + s
    end do
end subroutine
subroutine add_one(a)
    real, intent(inout) :: a(:)
    integer :: i
    do concurrent (i = 1:size(a))
        a(i) = a(i) + 1
    end do
end subroutine
subroutine twice(f, a)
    procedure(update) :: f
    real, intent(inout) :: a(:)
    call f(a)
    call f(a)
end subroutine
integer function rescale(a, f)
    real, intent(inout) :: a(:)
    real, intent(in) :: f
    integer :: i
    do concurrent (i = 1:size(a))
        a(i) = a(i)*f
    end do
    rescale = size(a)
end function
end program
