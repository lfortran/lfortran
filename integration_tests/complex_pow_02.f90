module complex_pow_02_mod
    implicit none
contains
    subroutine complex8_int_pow_loop(npw, nhnt, nhtol, vkb1, sk, vkb)
        integer, intent(in) :: npw, nhnt
        integer, intent(in) :: nhtol(nhnt)
        real(8), intent(in) :: vkb1(npw, nhnt)
        complex(8), intent(in) :: sk(npw)
        complex(8), intent(out) :: vkb(npw, nhnt)
        integer :: ih, ig
        complex(8) :: pref

        do ih = 1, nhnt
            do ig = 1, npw
                pref = (0.0d0, -1.0d0) ** nhtol(ih)
                vkb(ig, ih) = vkb1(ig, ih) * sk(ig) * pref
            end do
        end do
    end subroutine complex8_int_pow_loop

    subroutine complex4_int_pow_loop(npw, nhnt, nhtol, vkb1, sk, vkb)
        integer, intent(in) :: npw, nhnt
        integer, intent(in) :: nhtol(nhnt)
        real(4), intent(in) :: vkb1(npw, nhnt)
        complex(4), intent(in) :: sk(npw)
        complex(4), intent(out) :: vkb(npw, nhnt)
        integer :: ih, ig
        complex(4) :: pref

        do ih = 1, nhnt
            do ig = 1, npw
                pref = (0.0, -1.0) ** nhtol(ih)
                vkb(ig, ih) = vkb1(ig, ih) * sk(ig) * pref
            end do
        end do
    end subroutine complex4_int_pow_loop

    subroutine complex8_complex_pow_loop(npw, nhnt, exps, sk, out_arr)
        integer, intent(in) :: npw, nhnt
        complex(8), intent(in) :: exps(nhnt)
        complex(8), intent(in) :: sk(npw)
        complex(8), intent(out) :: out_arr(npw, nhnt)
        integer :: ih, ig
        complex(8) :: pref

        do ih = 1, nhnt
            do ig = 1, npw
                pref = (2.0d0, 1.0d0) ** exps(ih)
                out_arr(ig, ih) = sk(ig) * pref
            end do
        end do
    end subroutine complex8_complex_pow_loop
end module complex_pow_02_mod

program complex_pow_02
    use complex_pow_02_mod
    implicit none
    integer, parameter :: npw = 32, nhnt = 6
    integer :: nhtol(nhnt), ih, ig
    real(8) :: vkb1_8(npw, nhnt)
    complex(8) :: sk_8(npw), vkb_8(npw, nhnt), exps_8(nhnt), out_8(npw, nhnt)
    complex(8) :: expected_8, pref_8
    real(4) :: vkb1_4(npw, nhnt)
    complex(4) :: sk_4(npw), vkb_4(npw, nhnt), expected_4, pref_4

    nhtol = [-2, -1, 0, 1, 2, 3]
    do ih = 1, nhnt
        do ig = 1, npw
            vkb1_8(ig, ih) = real(ig + ih, kind=8) * 0.25d0
            vkb1_4(ig, ih) = real(ig + ih, kind=4) * 0.25
        end do
        exps_8(ih) = cmplx(real(ih - 2, kind=8) * 0.5d0, 0.25d0, kind=8)
    end do
    do ig = 1, npw
        sk_8(ig) = cmplx(real(ig, kind=8), -real(ig, kind=8) * 0.5d0, kind=8)
        sk_4(ig) = cmplx(real(ig, kind=4), -real(ig, kind=4) * 0.5, kind=4)
    end do

    call complex8_int_pow_loop(npw, nhnt, nhtol, vkb1_8, sk_8, vkb_8)
    call complex4_int_pow_loop(npw, nhnt, nhtol, vkb1_4, sk_4, vkb_4)
    call complex8_complex_pow_loop(npw, nhnt, exps_8, sk_8, out_8)

    do ih = 1, nhnt
        select case (nhtol(ih))
        case (-2)
            pref_8 = (-1.0d0, 0.0d0)
            pref_4 = (-1.0, 0.0)
        case (-1)
            pref_8 = (0.0d0, 1.0d0)
            pref_4 = (0.0, 1.0)
        case (0)
            pref_8 = (1.0d0, 0.0d0)
            pref_4 = (1.0, 0.0)
        case (1)
            pref_8 = (0.0d0, -1.0d0)
            pref_4 = (0.0, -1.0)
        case (2)
            pref_8 = (-1.0d0, 0.0d0)
            pref_4 = (-1.0, 0.0)
        case (3)
            pref_8 = (0.0d0, 1.0d0)
            pref_4 = (0.0, 1.0)
        end select
        do ig = 1, npw
            expected_8 = vkb1_8(ig, ih) * sk_8(ig) * pref_8
            if (abs(vkb_8(ig, ih) - expected_8) > 1.0d-12) error stop 1
            expected_4 = vkb1_4(ig, ih) * sk_4(ig) * pref_4
            if (abs(vkb_4(ig, ih) - expected_4) > 1.0e-5) error stop 2
            expected_8 = sk_8(ig) * ((2.0d0, 1.0d0) ** exps_8(ih))
            if (abs(out_8(ig, ih) - expected_8) > 1.0d-11) error stop 3
        end do
    end do
    print *, "ok"
end program complex_pow_02
