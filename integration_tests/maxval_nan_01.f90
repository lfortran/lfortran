program maxval_nan_01
    ! MAXVAL and MINVAL of real arrays skip NaN elements, wherever they are, and
    ! give NaN only when every selected element is NaN, like GFortran and Flang
    ! (#16142). NaN is processor dependent and --fast assumes there is none.
    use, intrinsic :: ieee_arithmetic, only: ieee_value, &
        ieee_is_nan, ieee_positive_inf, ieee_quiet_nan
    implicit none

    call cases4()
    call cases8()
    print *, "ok"

contains

    subroutine cases4()
        real(4) :: n, p, h, a(3), g(2,3), v2(2), v3(3)
        logical :: t(3), f(3)
        n = ieee_value(n, ieee_quiet_nan)
        p = ieee_value(p, ieee_positive_inf)
        h = huge(h)
        t = .true.
        f = .false.

        ! Whole arrays of constant shape
        a = [1._4, n, 3._4]
        call same4(minval(a), 1._4, 0, 1)
        a = [3._4, n, 1._4]
        call same4(maxval(a), 3._4, 0, 2)
        g(1,:) = [1._4, n, 3._4]
        g(2,:) = n
        v2 = minval(g, dim=2)
        call same4(v2(1), 1._4, 0, 3)
        call same4(v2(2), n, 0, 4)
        v3 = maxval(g, dim=1)
        call same4(v3(1), 1._4, 0, 5)
        call same4(v3(2), n, 0, 6)
        call same4(v3(3), 3._4, 0, 7)

        ! NaN first, in the middle and last
        call check4([n, 2._4, 3._4], t, 3._4, 2._4, 1)
        call check4([1._4, n, 3._4], t, 3._4, 1._4, 2)
        call check4([3._4, n, 1._4], t, 3._4, 1._4, 3)
        call check4([1._4, 2._4, n], t, 2._4, 1._4, 4)
        call check4([n, -2._4, n], t, -2._4, -2._4, 5)
        ! Only NaN
        call check4([n, n, n], t, n, n, 6)
        call check4([n], t(1:1), n, n, 7)
        ! NaN and infinities
        call check4([-p, n, p], t, p, -p, 8)
        call check4([n, p, n], t, p, p, 9)
        call check4([n, -p, n], t, -p, -p, 10)
        call check4([-p, n], t(1:2), -p, -p, 11)
        call check4([n, -p], t(1:2), -p, -p, 12)
        call check4([p, n], t(1:2), p, p, 13)
        call check4([n, p], t(1:2), p, p, 14)
        ! NaN and -huge or huge
        call check4([n, -h, -p], t, -h, -p, 15)
        call check4([-p, -h, n], t, -h, -p, 16)
        call check4([p, h, n], t, p, h, 17)
        call check4([n, h], t(1:2), h, h, 18)
        ! The mask selects NaN and a number, only NaN, neither or nothing
        call check4([1._4, n, 3._4], [.true., .true., .false.], 1._4, 1._4, 19)
        call check4([1._4, n, 3._4], [.false., .true., .false.], n, n, 20)
        call check4([-p, n, p], [.true., .true., .false.], -p, -p, 21)
        call check4([n, 2._4, n], [.false., .true., .false.], 2._4, 2._4, 22)
        call check4([n, n, n], f, -h, h, 23)
    end subroutine

    ! Checks MAXVAL and MINVAL of `x` with the mask `m` in every form. The
    ! expected results are `emax` and `emin`.
    subroutine check4(x, m, emax, emin, id)
        real(4), intent(in) :: x(:), emax, emin
        logical, intent(in) :: m(:)
        integer, intent(in) :: id
        real(4) :: s(3*size(x)), b(size(x),3), c(3,size(x)), one(size(x))
        real(4) :: r, r3(3)
        logical :: ms(3*size(x)), mb(size(x),3), mc(3,size(x)), yes
        integer :: n, d
        n = size(x)
        one = 1
        yes = .true.
        ! `x` is surrounded by elements that no section may read
        s(1::3) = 100
        s(2::3) = x
        s(3::3) = -100
        ms = .true.
        ms(2::3) = m
        b(:,1) = x
        b(:,2) = 2
        b(:,3) = x
        c = transpose(b)
        mb(:,1) = m
        mb(:,2) = .true.
        mb(:,3) = m
        mc = transpose(mb)

        r = maxval(x, mask=m);                   call same4(r, emax, id, 1)
        r = minval(x, mask=m);                   call same4(r, emin, id, 2)
        r = maxval(x(n:1:-1), mask=m(n:1:-1));   call same4(r, emax, id, 3)
        r = minval(s(2::3), mask=ms(2::3));      call same4(r, emin, id, 4)
        r = maxval(x, dim=1, mask=m);            call same4(r, emax, id, 5)
        r = minval(x, dim=1, mask=m);            call same4(r, emin, id, 6)
        r = maxval(b(:,1:3:2), mask=mb(:,1:3:2)); call same4(r, emax, id, 7)
        r = minval(c(1:3:2,:), mask=mc(1:3:2,:)); call same4(r, emin, id, 8)
        ! An elementwise expression as the array and as the mask
        r = maxval(x*one, mask=m);               call same4(r, emax, id, 9)
        r = minval(x*one, mask=m);               call same4(r, emin, id, 10)
        r = maxval(s(2::3)*one, mask=m .and. one > 0); call same4(r, emax, id, 11)
        r = minval(x, mask=m .and. one > 0);     call same4(r, emin, id, 12)
        r = -minval(-abs(b(:,1:3:2))*sign(1._4, b(:,1:3:2)), mask=mb(:,1:3:2))
        call same4(r, emax, id, 13)
        ! DIM=, for a result element of `x` next to one of finite elements
        r = 2
        if (n == 0) r = -huge(r)
        do d = 1, 2
            if (d == 1) r3 = maxval(b, dim=d, mask=mb)
            if (d == 2) r3 = maxval(c, dim=d, mask=mc)
            call same4(r3(1), emax, id, 14)
            call same4(r3(2), r, id, 15)
            call same4(r3(3), emax, id, 16)
        end do
        if (n == 0) r = huge(r)
        r3 = minval(b, dim=1, mask=mb)
        call same4(r3(1), emin, id, 17)
        call same4(r3(2), r, id, 18)
        r3 = minval(c, dim=2, mask=mc)
        call same4(r3(2), r, id, 19)
        call same4(r3(3), emin, id, 20)
        r3(1:2) = minval(c(1:3:2,:), dim=2, mask=mc(1:3:2,:))
        call same4(r3(1), emin, id, 21)
        call same4(r3(2), emin, id, 22)

        if (.not. all(m)) return
        r = maxval(x);                           call same4(r, emax, id, 31)
        r = minval(x);                           call same4(r, emin, id, 32)
        r = maxval(s(2::3));                     call same4(r, emax, id, 33)
        r = minval(x(n:1:-1));                   call same4(r, emin, id, 34)
        r = maxval(x, dim=1);                    call same4(r, emax, id, 35)
        r = maxval(c(1:3:2,:));                  call same4(r, emax, id, 36)
        r = minval(b(:,1:3:2));                  call same4(r, emin, id, 37)
        r = maxval(x*one);                       call same4(r, emax, id, 38)
        r = minval(s(2::3)*one);                 call same4(r, emin, id, 39)
        r = minval(abs(c(1:3:2,:))*sign(1._4, c(1:3:2,:)))
        call same4(r, emin, id, 40)
        r = maxval(x, mask=yes);                 call same4(r, emax, id, 41)
        r = 2
        if (n == 0) r = -huge(r)
        r3 = maxval(b, dim=1)
        call same4(r3(1), emax, id, 42)
        call same4(r3(2), r, id, 43)
        r3 = maxval(c, dim=2)
        call same4(r3(2), r, id, 44)
        call same4(r3(3), emax, id, 45)
        r3(1:2) = minval(b(:,1:3:2), dim=1)
        call same4(r3(1), emin, id, 46)
        call same4(r3(2), emin, id, 47)
    end subroutine

    subroutine same4(r, e, id, form)
        real(4), intent(in) :: r, e
        integer, intent(in) :: id, form
        if (ieee_is_nan(e) .and. ieee_is_nan(r)) return
        if (r == e) return
        print *, "real(4): case", id, " form", form, ": ", r, " expected ", e
        error stop
    end subroutine

    subroutine cases8()
        real(8) :: n, p, h, a(3), g(2,3), v2(2), v3(3)
        logical :: t(3), f(3)
        n = ieee_value(n, ieee_quiet_nan)
        p = ieee_value(p, ieee_positive_inf)
        h = huge(h)
        t = .true.
        f = .false.

        ! Whole arrays of constant shape
        a = [1._8, n, 3._8]
        call same8(minval(a), 1._8, 0, 1)
        a = [3._8, n, 1._8]
        call same8(maxval(a), 3._8, 0, 2)
        g(1,:) = [1._8, n, 3._8]
        g(2,:) = n
        v2 = minval(g, dim=2)
        call same8(v2(1), 1._8, 0, 3)
        call same8(v2(2), n, 0, 4)
        v3 = maxval(g, dim=1)
        call same8(v3(1), 1._8, 0, 5)
        call same8(v3(2), n, 0, 6)
        call same8(v3(3), 3._8, 0, 7)

        ! NaN first, in the middle and last
        call check8([n, 2._8, 3._8], t, 3._8, 2._8, 1)
        call check8([1._8, n, 3._8], t, 3._8, 1._8, 2)
        call check8([3._8, n, 1._8], t, 3._8, 1._8, 3)
        call check8([1._8, 2._8, n], t, 2._8, 1._8, 4)
        call check8([n, -2._8, n], t, -2._8, -2._8, 5)
        ! Only NaN
        call check8([n, n, n], t, n, n, 6)
        call check8([n], t(1:1), n, n, 7)
        ! NaN and infinities
        call check8([-p, n, p], t, p, -p, 8)
        call check8([n, p, n], t, p, p, 9)
        call check8([n, -p, n], t, -p, -p, 10)
        call check8([-p, n], t(1:2), -p, -p, 11)
        call check8([n, -p], t(1:2), -p, -p, 12)
        call check8([p, n], t(1:2), p, p, 13)
        call check8([n, p], t(1:2), p, p, 14)
        ! NaN and -huge or huge
        call check8([n, -h, -p], t, -h, -p, 15)
        call check8([-p, -h, n], t, -h, -p, 16)
        call check8([p, h, n], t, p, h, 17)
        call check8([n, h], t(1:2), h, h, 18)
        ! The mask selects NaN and a number, only NaN, neither or nothing
        call check8([1._8, n, 3._8], [.true., .true., .false.], 1._8, 1._8, 19)
        call check8([1._8, n, 3._8], [.false., .true., .false.], n, n, 20)
        call check8([-p, n, p], [.true., .true., .false.], -p, -p, 21)
        call check8([n, 2._8, n], [.false., .true., .false.], 2._8, 2._8, 22)
        call check8([n, n, n], f, -h, h, 23)
    end subroutine

    ! Checks MAXVAL and MINVAL of `x` with the mask `m` in every form. The
    ! expected results are `emax` and `emin`.
    subroutine check8(x, m, emax, emin, id)
        real(8), intent(in) :: x(:), emax, emin
        logical, intent(in) :: m(:)
        integer, intent(in) :: id
        real(8) :: s(3*size(x)), b(size(x),3), c(3,size(x)), one(size(x))
        real(8) :: r, r3(3)
        logical :: ms(3*size(x)), mb(size(x),3), mc(3,size(x)), yes
        integer :: n, d
        n = size(x)
        one = 1
        yes = .true.
        ! `x` is surrounded by elements that no section may read
        s(1::3) = 100
        s(2::3) = x
        s(3::3) = -100
        ms = .true.
        ms(2::3) = m
        b(:,1) = x
        b(:,2) = 2
        b(:,3) = x
        c = transpose(b)
        mb(:,1) = m
        mb(:,2) = .true.
        mb(:,3) = m
        mc = transpose(mb)

        r = maxval(x, mask=m);                   call same8(r, emax, id, 1)
        r = minval(x, mask=m);                   call same8(r, emin, id, 2)
        r = maxval(x(n:1:-1), mask=m(n:1:-1));   call same8(r, emax, id, 3)
        r = minval(s(2::3), mask=ms(2::3));      call same8(r, emin, id, 4)
        r = maxval(x, dim=1, mask=m);            call same8(r, emax, id, 5)
        r = minval(x, dim=1, mask=m);            call same8(r, emin, id, 6)
        r = maxval(b(:,1:3:2), mask=mb(:,1:3:2)); call same8(r, emax, id, 7)
        r = minval(c(1:3:2,:), mask=mc(1:3:2,:)); call same8(r, emin, id, 8)
        ! An elementwise expression as the array and as the mask
        r = maxval(x*one, mask=m);               call same8(r, emax, id, 9)
        r = minval(x*one, mask=m);               call same8(r, emin, id, 10)
        r = maxval(s(2::3)*one, mask=m .and. one > 0); call same8(r, emax, id, 11)
        r = minval(x, mask=m .and. one > 0);     call same8(r, emin, id, 12)
        r = -minval(-abs(b(:,1:3:2))*sign(1._8, b(:,1:3:2)), mask=mb(:,1:3:2))
        call same8(r, emax, id, 13)
        ! DIM=, for a result element of `x` next to one of finite elements
        r = 2
        if (n == 0) r = -huge(r)
        do d = 1, 2
            if (d == 1) r3 = maxval(b, dim=d, mask=mb)
            if (d == 2) r3 = maxval(c, dim=d, mask=mc)
            call same8(r3(1), emax, id, 14)
            call same8(r3(2), r, id, 15)
            call same8(r3(3), emax, id, 16)
        end do
        if (n == 0) r = huge(r)
        r3 = minval(b, dim=1, mask=mb)
        call same8(r3(1), emin, id, 17)
        call same8(r3(2), r, id, 18)
        r3 = minval(c, dim=2, mask=mc)
        call same8(r3(2), r, id, 19)
        call same8(r3(3), emin, id, 20)
        r3(1:2) = minval(c(1:3:2,:), dim=2, mask=mc(1:3:2,:))
        call same8(r3(1), emin, id, 21)
        call same8(r3(2), emin, id, 22)

        if (.not. all(m)) return
        r = maxval(x);                           call same8(r, emax, id, 31)
        r = minval(x);                           call same8(r, emin, id, 32)
        r = maxval(s(2::3));                     call same8(r, emax, id, 33)
        r = minval(x(n:1:-1));                   call same8(r, emin, id, 34)
        r = maxval(x, dim=1);                    call same8(r, emax, id, 35)
        r = maxval(c(1:3:2,:));                  call same8(r, emax, id, 36)
        r = minval(b(:,1:3:2));                  call same8(r, emin, id, 37)
        r = maxval(x*one);                       call same8(r, emax, id, 38)
        r = minval(s(2::3)*one);                 call same8(r, emin, id, 39)
        r = minval(abs(c(1:3:2,:))*sign(1._8, c(1:3:2,:)))
        call same8(r, emin, id, 40)
        r = maxval(x, mask=yes);                 call same8(r, emax, id, 41)
        r = 2
        if (n == 0) r = -huge(r)
        r3 = maxval(b, dim=1)
        call same8(r3(1), emax, id, 42)
        call same8(r3(2), r, id, 43)
        r3 = maxval(c, dim=2)
        call same8(r3(2), r, id, 44)
        call same8(r3(3), emax, id, 45)
        r3(1:2) = minval(b(:,1:3:2), dim=1)
        call same8(r3(1), emin, id, 46)
        call same8(r3(2), emin, id, 47)
    end subroutine

    subroutine same8(r, e, id, form)
        real(8), intent(in) :: r, e
        integer, intent(in) :: id, form
        if (ieee_is_nan(e) .and. ieee_is_nan(r)) return
        if (r == e) return
        print *, "real(8): case", id, " form", form, ": ", r, " expected ", e
        error stop
    end subroutine

end program
