program maxval_infinity_01
    ! MAXVAL of elements that are all -Infinity is -Infinity, not -huge, and
    ! MINVAL of elements that are all +Infinity is +Infinity, not huge. Only
    ! when no element is selected is the result -huge or huge (#16154).
    use, intrinsic :: ieee_arithmetic, only: ieee_value, &
        ieee_positive_inf
    implicit none

    call cases4()
    call cases8()
    print *, "ok"

contains

    subroutine cases4()
        real(4) :: p, h, x0(0), a(3), g(2,2), v(2)
        logical :: t(3), f(3), m0(0)
        p = ieee_value(p, ieee_positive_inf)
        h = huge(h)
        t = .true.
        f = .false.

        a = -p
        ! Whole arrays of constant shape
        a(2) = -p
        call same4(maxval(a), -p, 0, 1)
        g = -p
        call same4(maxval(g), -p, 0, 2)
        v = maxval(g, dim=1)
        call same4(v(1), -p, 0, 3)
        call same4(v(2), -p, 0, 4)
        v = maxval(g, dim=2, mask=g < 0)
        call same4(v(1), -p, 0, 5)
        call same4(v(2), -p, 0, 6)
        g = p
        call same4(minval(g), p, 0, 7)

        call check4([-p, -p, -p], t, -p, -p, 1)
        call check4([p, p, p], t, p, p, 2)
        call check4([-p], t(1:1), -p, -p, 3)
        call check4([p], t(1:1), p, p, 4)
        ! -huge and huge are elements like any other
        call check4([-p, -h, -p], t, -h, -p, 5)
        call check4([-h, -p], t(1:2), -h, -p, 6)
        call check4([p, h, p], t, p, h, 7)
        call check4([h, p], t(1:2), p, h, 8)
        call check4([-h, -h], t(1:2), -h, -h, 9)
        call check4([p, 1._4, -p], t, p, -p, 10)
        call check4([-p, 1._4, -p], t, 1._4, -p, 11)
        call check4([p, 1._4, p], t, p, 1._4, 12)
        ! The mask selects only infinities, or nothing
        call check4([1._4, -p, 3._4], [.false., .true., .false.], -p, -p, 13)
        call check4([1._4, 2._4, p], [.false., .false., .true.], p, p, 14)
        call check4([-p, -p, -p], f, -h, h, 15)
        call check4([1._4, 2._4, 3._4], f, -h, h, 16)
        ! No elements
        m0 = .true.
        call check4(x0, m0, -h, h, 17)
    end subroutine

    ! Checks MAXVAL and MINVAL of `x` with the mask `m` in every form. The
    ! expected results are `emax` and `emin`.
    subroutine check4(x, m, emax, emin, id)
        real(4), intent(in) :: x(:), emax, emin
        logical, intent(in) :: m(:)
        integer, intent(in) :: id
        real(4) :: s(3*size(x)), b(size(x),3), c(3,size(x))
        real(4) :: r, r3(3)
        logical :: ms(3*size(x)), mb(size(x),3), mc(3,size(x)), yes
        integer :: n, d
        n = size(x)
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
        ! The bits are compared, since --fast assumes no infinities
        if (transfer(r, 0_4) == transfer(e, 0_4)) return
        print *, "real(4): case", id, " form", form, ": ", r, " expected ", e
        error stop
    end subroutine

    subroutine cases8()
        real(8) :: p, h, x0(0), a(3), g(2,2), v(2)
        logical :: t(3), f(3), m0(0)
        p = ieee_value(p, ieee_positive_inf)
        h = huge(h)
        t = .true.
        f = .false.

        a = -p
        ! Whole arrays of constant shape
        a(2) = -p
        call same8(maxval(a), -p, 0, 1)
        g = -p
        call same8(maxval(g), -p, 0, 2)
        v = maxval(g, dim=1)
        call same8(v(1), -p, 0, 3)
        call same8(v(2), -p, 0, 4)
        v = maxval(g, dim=2, mask=g < 0)
        call same8(v(1), -p, 0, 5)
        call same8(v(2), -p, 0, 6)
        g = p
        call same8(minval(g), p, 0, 7)

        call check8([-p, -p, -p], t, -p, -p, 1)
        call check8([p, p, p], t, p, p, 2)
        call check8([-p], t(1:1), -p, -p, 3)
        call check8([p], t(1:1), p, p, 4)
        ! -huge and huge are elements like any other
        call check8([-p, -h, -p], t, -h, -p, 5)
        call check8([-h, -p], t(1:2), -h, -p, 6)
        call check8([p, h, p], t, p, h, 7)
        call check8([h, p], t(1:2), p, h, 8)
        call check8([-h, -h], t(1:2), -h, -h, 9)
        call check8([p, 1._8, -p], t, p, -p, 10)
        call check8([-p, 1._8, -p], t, 1._8, -p, 11)
        call check8([p, 1._8, p], t, p, 1._8, 12)
        ! The mask selects only infinities, or nothing
        call check8([1._8, -p, 3._8], [.false., .true., .false.], -p, -p, 13)
        call check8([1._8, 2._8, p], [.false., .false., .true.], p, p, 14)
        call check8([-p, -p, -p], f, -h, h, 15)
        call check8([1._8, 2._8, 3._8], f, -h, h, 16)
        ! No elements
        m0 = .true.
        call check8(x0, m0, -h, h, 17)
    end subroutine

    ! Checks MAXVAL and MINVAL of `x` with the mask `m` in every form. The
    ! expected results are `emax` and `emin`.
    subroutine check8(x, m, emax, emin, id)
        real(8), intent(in) :: x(:), emax, emin
        logical, intent(in) :: m(:)
        integer, intent(in) :: id
        real(8) :: s(3*size(x)), b(size(x),3), c(3,size(x))
        real(8) :: r, r3(3)
        logical :: ms(3*size(x)), mb(size(x),3), mc(3,size(x)), yes
        integer :: n, d
        n = size(x)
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
        ! The bits are compared, since --fast assumes no infinities
        if (transfer(r, 0_8) == transfer(e, 0_8)) return
        print *, "real(8): case", id, " form", form, ": ", r, " expected ", e
        error stop
    end subroutine

end program
