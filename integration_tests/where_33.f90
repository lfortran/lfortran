module where_33_mod
implicit none
integer :: mx(4)
contains
    elemental integer function must_be_nonzero(x)
        integer, intent(in) :: x
        if (x == 0) error stop "evaluated masked-out element"
        must_be_nonzero = 10 / x
    end function

    pure integer function get_n()
        get_n = mx(1)
    end function

    elemental integer function f_auto(x)
        integer, intent(in) :: x
        integer :: tmp(mx(1))
        tmp = 1
        f_auto = x + size(tmp) * 10
    end function

    elemental integer function f_spec_fn(x)
        integer, intent(in) :: x
        integer :: tmp(get_n())
        tmp = 1
        f_spec_fn = x + size(tmp) * 10
    end function

    elemental integer function f_blk_auto(x)
        integer, intent(in) :: x
        block
            integer :: tmp(mx(1))
            tmp = 1
            f_blk_auto = x + size(tmp) * 10
        end block
    end function
end module

! Split nested WHERE/ELSEWHERE masks must evaluate elemental operations only
! where the enclosing control mask is true (F2018 10.2.3.2), and elemental
! functions reading the assignment target in local specification expressions
! must not be evaluated in place. GFortran 15/16 fails both patterns (it
! evaluates nested WHERE/ELSEWHERE mask operations such as elemental calls and
! 10 / a unconditionally before combining with the outer mask—raising SIGFPE on
! x86_64 when a == 0—and does not inspect elemental bodies in WHERE), so this
! test is run with LFortran only.
program where_33
use where_33_mod
implicit none
integer :: a(4), b(4), c(4), d(4), y(4)
logical :: m(4)

! Split nested WHERE and masked ELSEWHERE must not call must_be_nonzero where a == 0
a = [2, 0, 5, 0]
b = 0; c = 0; d = 0
where (a /= 0)
    b = 1
    where (must_be_nonzero(a) + 1 > 3)
        c = 7
        d = c(4:1:-1)
    elsewhere (must_be_nonzero(a) + 1 > 2)
        c = 3
        d = c(4:1:-1)
    end where
end where
if (any(b /= [1, 0, 1, 0])) error stop 1
if (any(c /= [7, 0, 3, 0])) error stop 2
if (any(d /= [0, 0, 0, 0])) error stop 3

! Split nested WHERE and masked ELSEWHERE must not hoist 10 / a outside where (a /= 0)
a = [2, 0, 5, 0]
b = 0; c = 0; d = 0
where (a /= 0)
    b = 1
    where (10 / a > 2)
        c = 7
        d = c(4:1:-1)
    elsewhere (10 / a > 1)
        c = 3
        d = c(4:1:-1)
    end where
end where
if (any(b /= [1, 0, 1, 0])) error stop 4
if (any(c /= [7, 0, 3, 0])) error stop 5
if (any(d /= [0, 0, 0, 0])) error stop 6

! Automatic array bounds reading the assignment target directly, through a
! specification function, and inside a BLOCK construct
m = [.true., .false., .true., .true.]

mx = [1, 2, 3, 4]
mx = f_auto(mx)
if (any(mx /= [11, 12, 13, 14])) error stop 7

mx = [1, 2, 3, 4]
where (m)
    mx = f_auto(mx)
end where
if (any(mx /= [11, 2, 13, 14])) error stop 8

mx = [1, 2, 3, 4]
y = 0
where (m)
    y = 1
    mx = f_auto(mx) + y
end where
if (any(mx /= [12, 2, 14, 15])) error stop 9

mx = [1, 2, 3, 4]
mx = f_spec_fn(mx)
if (any(mx /= [11, 12, 13, 14])) error stop 10

mx = [1, 2, 3, 4]
where (m)
    mx = f_spec_fn(mx)
end where
if (any(mx /= [11, 2, 13, 14])) error stop 11

mx = [1, 2, 3, 4]
mx = f_blk_auto(mx)
if (any(mx /= [11, 12, 13, 14])) error stop 12

mx = [1, 2, 3, 4]
where (m)
    mx = f_blk_auto(mx)
end where
if (any(mx /= [11, 2, 13, 14])) error stop 13

print *, "ok"
end program
