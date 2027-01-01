! DTIME is a GNU extension: the CPU time since its previous call, or since the
! start of the program in its first call. Test the function and subroutine forms.
program dtime_01
    implicit none
    real(4), parameter :: eps = 1.0e-3
    real(4) :: before(2), after(2), t(2), r, total, big(4), shifted(0:1), b(2)
    real(4), allocatable :: a(:)
    real(4) :: e1, e2

    ! The first call returns the time since the start of the program
    call burn(0.05)
    e1 = etime(before)
    t = -1.0
    r = dtime(t)
    e2 = etime(after)
    call check(t, r, 1)
    if (r < e1 - eps .or. r > e2 + eps) error stop 4
    if (t(1) < before(1) - eps .or. t(1) > after(1) + eps) error stop 5
    if (t(2) < before(2) - eps .or. t(2) > after(2) + eps) error stop 6
    total = r

    ! Later calls return the time since the previous call, so the sum of all
    ! results is the total time
    call burn(0.05)
    r = dtime(t)
    call check(t, r, 7)
    if (r < 0.05 - eps) error stop 10
    total = total + r
    if (total > etime(after) + eps) error stop 11

    ! Subroutine form, sharing the previous call with the function form
    call burn(0.05)
    t = -1.0
    r = -1.0
    call dtime(t, r)
    call check(t, r, 12)
    if (r < 0.05 - eps) error stop 15
    total = total + r
    if (total > etime(after) + eps) error stop 16

    ! Keyword arguments and an allocatable array
    allocate(a(2))
    a = -1.0
    r = -1.0
    call dtime(time=r, values=a)
    call check(a, r, 17)
    total = total + r
    a = -1.0
    r = dtime(a)
    call check(a, r, 20)
    total = total + r

    ! Array section, and a lower bound other than 1
    big = -9.0
    r = dtime(big(2:3))
    call check(big(2:3), r, 23)
    if (big(1) /= -9.0 .or. big(4) /= -9.0) error stop 26
    total = total + r
    shifted = -1.0
    r = dtime(shifted)
    call check(shifted, r, 27)
    total = total + r

    ! The result assigned to an array comes from one call
    t = -1.0
    b = -1.0
    b = dtime(t)
    call check(t, b(1), 30)
    if (b(2) /= b(1)) error stop 33
    total = total + b(1)

    e1 = etime(before)
    if (total > e1 + eps) error stop 34
    r = dtime(t)
    total = total + r
    if (total < e1 - eps) error stop 35
    print *, "ok"

contains

    subroutine burn(seconds)
        ! Use at least the given CPU time
        real(4), intent(in) :: seconds
        real(4) :: start, now, ta(2)
        real(8) :: s
        integer :: i
        start = etime(ta)
        s = 0
        do
            do i = 1, 10000
                s = s + sin(real(i, 8))
            end do
            now = etime(ta)
            if (now - start >= seconds) exit
        end do
        if (s == 1.0d30) print *, s
    end subroutine

    subroutine check(values, res, code)
        real(4), intent(in) :: values(:), res
        integer, intent(in) :: code
        if (res < 0.0) error stop code
        if (values(1) < 0.0 .or. values(2) < 0.0) error stop code + 1
        if (abs(res - (values(1) + values(2))) > 1.0e-5) error stop code + 2
    end subroutine

end program
