! A do concurrent that calls two pure procedures that call each other. The
! device code has no lowering of a procedure that calls itself through
! another, on any device, so the loop is on the unsupported list: a compile
! error, or with --gpu-allow-cpu-fallback a loop that runs on the CPU. A
! procedure that calls itself directly is offloaded, as the second loop
! shows.
module gpu_unsupported_11_m
implicit none
contains

    pure recursive integer function ping(k, d) result(r)
        integer, intent(in) :: k, d
        if (d <= 0) then
            r = k
        else
            r = pong(k + 1, d - 1)
        end if
    end function

    pure recursive integer function pong(k, d) result(r)
        integer, intent(in) :: k, d
        if (d <= 0) then
            r = -k
        else
            r = ping(2*k, d - 1)
        end if
    end function

    pure recursive integer function fact(k) result(r)
        integer, intent(in) :: k
        if (k <= 1) then
            r = 1
        else
            r = k*fact(k - 1)
        end if
    end function

end module

program gpu_unsupported_11
use gpu_unsupported_11_m
implicit none
integer, parameter :: n = 3000
integer :: a(n), b(n), i
do concurrent (i = 1:n)
    a(i) = ping(i, mod(i, 4))
end do
do concurrent (i = 1:n)
    b(i) = fact(mod(i, 6))
end do
do i = 1, n
    select case (mod(i, 4))
    case (0)
        if (a(i) /= i) error stop 1
    case (1)
        if (a(i) /= -(i + 1)) error stop 2
    case (2)
        if (a(i) /= 2*(i + 1)) error stop 3
    case (3)
        if (a(i) /= -(2*(i + 1) + 1)) error stop 4
    end select
end do
if (sum(b) /= 500*(1 + 1 + 2 + 6 + 24 + 120)) error stop 5
print *, sum(a), sum(b)
end program
