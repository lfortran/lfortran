! Split nested WHERE/ELSEWHERE constructs with cross-element reads, and
! elementwise WHERE assignments reading scalar elements of their own target
! are not evaluated in place.
program where_32
implicit none
integer :: a(4), b(4), c(4), d(4), mx(4)
logical :: m(4)

! Split nested WHERE/ELSEWHERE (non-zero divisors so GFortran also passes;
! the zero-divisor guarded-mask test is in where_33.f90)
a = [2, 10, 5, 2]
b = 0; c = 0; d = 0
where (a < 10)
    b = 1
    where (10 / a > 2)
        c = 7
        d = c(4:1:-1)
    elsewhere (10 / a > 1)
        c = 3
        d = c(4:1:-1)
    end where
end where
if (any(b /= [1, 0, 1, 1])) error stop 1
if (any(c /= [7, 0, 3, 7])) error stop 2
if (any(d /= [7, 0, 0, 7])) error stop 3

! Elementwise WHERE assignment whose RHS reads a scalar element of its target
m = .true.
mx = [1, 2, 3, 4]
where (m)
    mx = mx + mx(1)
end where
if (any(mx /= [2, 3, 4, 5])) error stop 4

mx = [1, 2, 3, 4]
where (m)
    mx = min(max(mx, mx(1) + 2), 10)
end where
if (any(mx /= [3, 3, 3, 4])) error stop 5

print *, "ok"
end program
