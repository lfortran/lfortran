program maxval_infinity_02
    ! As maxval_infinity_01, for MAXVAL and MINVAL of an elementwise expression,
    ! which is not evaluated into an array first: all -Infinity gives -Infinity
    ! and all +Infinity gives +Infinity (#16154). --fast assumes no infinities.
    use, intrinsic :: ieee_arithmetic, only: ieee_value, &
        ieee_positive_inf
    implicit none

    call cases4()
    call cases8()
    print *, "ok"

contains

    subroutine cases4()
        real(4) :: p, h, x0(0)
        logical :: t(3), f(3), m0(0)
        p = ieee_value(p, ieee_positive_inf)
        h = huge(h)
        t = .true.
        f = .false.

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

    ! Checks MAXVAL and MINVAL of `x` with the mask `m` in elementwise
    ! expressions. The expected results are `emax` and `emin`.
    subroutine check4(x, m, emax, emin, id)
        real(4), intent(in) :: x(:), emax, emin
        logical, intent(in) :: m(:)
        integer, intent(in) :: id
        real(4) :: s(3*size(x)), b(size(x),3), c(3,size(x)), one(size(x))
        real(4) :: r
        logical :: mb(size(x),3)
        one = 1
        ! `x` is surrounded by elements that no section may read
        s(1::3) = 100
        s(2::3) = x
        s(3::3) = -100
        b(:,1) = x
        b(:,2) = 2
        b(:,3) = x
        c = transpose(b)
        mb(:,1) = m
        mb(:,2) = .true.
        mb(:,3) = m

        ! An elementwise expression as the array and as the mask
        r = maxval(x*one, mask=m);               call same4(r, emax, id, 9)
        r = minval(x*one, mask=m);               call same4(r, emin, id, 10)
        r = maxval(s(2::3)*one, mask=m .and. one > 0); call same4(r, emax, id, 11)
        r = minval(x, mask=m .and. one > 0);     call same4(r, emin, id, 12)
        r = -minval(-abs(b(:,1:3:2))*sign(1._4, b(:,1:3:2)), mask=mb(:,1:3:2))
        call same4(r, emax, id, 13)

        if (.not. all(m)) return
        r = maxval(x*one);                       call same4(r, emax, id, 38)
        r = minval(s(2::3)*one);                 call same4(r, emin, id, 39)
        r = minval(abs(c(1:3:2,:))*sign(1._4, c(1:3:2,:)))
        call same4(r, emin, id, 40)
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
        real(8) :: p, h, x0(0)
        logical :: t(3), f(3), m0(0)
        p = ieee_value(p, ieee_positive_inf)
        h = huge(h)
        t = .true.
        f = .false.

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

    ! Checks MAXVAL and MINVAL of `x` with the mask `m` in elementwise
    ! expressions. The expected results are `emax` and `emin`.
    subroutine check8(x, m, emax, emin, id)
        real(8), intent(in) :: x(:), emax, emin
        logical, intent(in) :: m(:)
        integer, intent(in) :: id
        real(8) :: s(3*size(x)), b(size(x),3), c(3,size(x)), one(size(x))
        real(8) :: r
        logical :: mb(size(x),3)
        one = 1
        ! `x` is surrounded by elements that no section may read
        s(1::3) = 100
        s(2::3) = x
        s(3::3) = -100
        b(:,1) = x
        b(:,2) = 2
        b(:,3) = x
        c = transpose(b)
        mb(:,1) = m
        mb(:,2) = .true.
        mb(:,3) = m

        ! An elementwise expression as the array and as the mask
        r = maxval(x*one, mask=m);               call same8(r, emax, id, 9)
        r = minval(x*one, mask=m);               call same8(r, emin, id, 10)
        r = maxval(s(2::3)*one, mask=m .and. one > 0); call same8(r, emax, id, 11)
        r = minval(x, mask=m .and. one > 0);     call same8(r, emin, id, 12)
        r = -minval(-abs(b(:,1:3:2))*sign(1._8, b(:,1:3:2)), mask=mb(:,1:3:2))
        call same8(r, emax, id, 13)

        if (.not. all(m)) return
        r = maxval(x*one);                       call same8(r, emax, id, 38)
        r = minval(s(2::3)*one);                 call same8(r, emin, id, 39)
        r = minval(abs(c(1:3:2,:))*sign(1._8, c(1:3:2,:)))
        call same8(r, emin, id, 40)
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
