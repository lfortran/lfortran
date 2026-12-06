! present() of an optional character dummy of a bind(c) procedure, for every
! kind of such dummy (len=* scalar, s(2), s(n), s(*), s(:), s(..), len=:
! pointer and allocatable scalars), with every kind of actual: omitted, a
! disassociated pointer, and an optional dummy of a bind(c) or other
! procedure (len=1 or len=* scalar, a(3), a(*), a(:), len=: pointer or
! allocatable) forwarded absent or present (F2018 15.5.2.12, 18.3.6).
module bindc_char_optional_matrix_01_m
    use iso_c_binding, only: c_char, c_int
    implicit none
    integer :: nfail = 0
contains
    ! Each callee returns -1 if `s` is absent, else len(s) if the first
    ! characters of its first two elements are "x" and "y" (of a scalar:
    ! its first character is "x"), else -2. A pointer or allocatable one
    ! returns -3 if it is disassociated or unallocated.
    integer(c_int) function k_sc(s) bind(c)
        character(kind=c_char, len=*), intent(in), optional :: s
        k_sc = -1
        if (present(s)) k_sc = merge(len(s), -2, s(1:1) == "x")
    end function

    integer(c_int) function k_e(s) bind(c)
        character(kind=c_char, len=*), intent(in), optional :: s(2)
        k_e = -1
        if (present(s)) k_e = merge(len(s), -2, &
            s(1)(1:1) == "x" .and. s(2)(1:1) == "y")
    end function

    integer(c_int) function k_n(n, s) bind(c)
        integer(c_int), value :: n
        character(kind=c_char, len=*), intent(in), optional :: s(n)
        k_n = -1
        if (present(s)) k_n = merge(len(s), -2, &
            size(s) == 2 .and. s(1)(1:1) == "x" .and. s(2)(1:1) == "y")
    end function

    integer(c_int) function k_z(s) bind(c)
        character(kind=c_char, len=*), intent(in), optional :: s(*)
        k_z = -1
        if (present(s)) k_z = merge(len(s), -2, &
            s(1)(1:1) == "x" .and. s(2)(1:1) == "y")
    end function

    integer(c_int) function k_s(s) bind(c)
        character(kind=c_char, len=*), intent(in), optional :: s(:)
        k_s = -1
        if (present(s)) k_s = merge(len(s), -2, &
            size(s) == 3 .and. s(1)(1:1) == "x" .and. s(2)(1:1) == "y")
    end function

    integer(c_int) function k_r(s) bind(c)
        character(kind=c_char, len=*), intent(in), optional :: s(..)
        k_r = -1
        if (.not. present(s)) return
        k_r = -2
        select rank (s)
        rank (0)
            if (s(1:1) == "x") k_r = len(s)
        rank (1)
            if (size(s) == 3 .and. s(1)(1:1) == "x" .and. &
                s(2)(1:1) == "y") k_r = len(s)
        end select
    end function

    integer(c_int) function k_dp(s) bind(c)
        character(kind=c_char, len=:), pointer, intent(in), optional :: s
        k_dp = -1
        if (.not. present(s)) return
        k_dp = -3
        if (associated(s)) k_dp = merge(len(s), -2, s(1:1) == "x")
    end function

    integer(c_int) function k_da(s) bind(c)
        character(kind=c_char, len=:), allocatable, intent(in), optional :: s
        k_da = -1
        if (.not. present(s)) return
        k_da = -3
        if (allocated(s)) k_da = merge(len(s), -2, s(1:1) == "x")
    end function

    ! Default character kind
    integer(c_int) function kd_sc(s) bind(c)
        character(len=*), intent(in), optional :: s
        kd_sc = -1
        if (present(s)) kd_sc = merge(len(s), -2, s(1:1) == "x")
    end function

    integer(c_int) function kd_e(s) bind(c)
        character(len=*), intent(in), optional :: s(2)
        kd_e = -1
        if (present(s)) kd_e = merge(len(s), -2, &
            s(1)(1:1) == "x" .and. s(2)(1:1) == "y")
    end function

    integer(c_int) function kd_z(s) bind(c)
        character(len=*), intent(in), optional :: s(*)
        kd_z = -1
        if (present(s)) kd_z = merge(len(s), -2, &
            s(1)(1:1) == "x" .and. s(2)(1:1) == "y")
    end function

    ! Forwarders: fb_* are bind(c), fp_* are not; each passes its optional
    ! dummy `a` to callee number `k` (1: k_sc, 2: k_e, 3: k_n, 4: k_z,
    ! 5: k_s, 6: k_r, 7: k_dp, 8: k_da, 11: kd_sc, 12: kd_e, 14: kd_z).
    ! The suffix names the dummy: s1, sz, sp, sa: len=1, len=*, len=:
    ! pointer, len=: allocatable scalar; e1, z1, d1: len=1 a(3), a(*), a(:);
    ! ez, zz, dz: len=* a(3), a(*), a(:); ap, aa: len=: pointer,
    ! allocatable a(:).
    integer(c_int) function fb_s1(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=1), intent(in), optional :: a
        select case (k)
        case (1); fb_s1 = k_sc(a)
        case default; fb_s1 = -9
        end select
    end function

    integer(c_int) function fb_sz(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=*), intent(in), optional :: a
        select case (k)
        case (1); fb_sz = k_sc(a)
        case (6); fb_sz = k_r(a)
        case default; fb_sz = -9
        end select
    end function

    integer(c_int) function fb_sp(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=:), pointer, intent(in), optional :: a
        select case (k)
        case (1); fb_sp = k_sc(a)
        case (6); fb_sp = k_r(a)
        case (7); fb_sp = k_dp(a)
        case default; fb_sp = -9
        end select
    end function

    integer(c_int) function fb_sa(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=:), allocatable, intent(in), optional :: a
        select case (k)
        case (1); fb_sa = k_sc(a)
        case (6); fb_sa = k_r(a)
        case (8); fb_sa = k_da(a)
        case default; fb_sa = -9
        end select
    end function

    integer(c_int) function fb_e1(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=1), intent(in), optional :: a(3)
        select case (k)
        case (2); fb_e1 = k_e(a)
        case (3); fb_e1 = k_n(2, a)
        case (4); fb_e1 = k_z(a)
        case (5); fb_e1 = k_s(a)
        case (6); fb_e1 = k_r(a)
        case default; fb_e1 = -9
        end select
    end function

    integer(c_int) function fb_z1(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=1), intent(in), optional :: a(*)
        select case (k)
        case (2); fb_z1 = k_e(a)
        case (3); fb_z1 = k_n(2, a)
        case (4); fb_z1 = k_z(a)
        case default; fb_z1 = -9
        end select
    end function

    integer(c_int) function fb_d1(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=1), intent(in), optional :: a(:)
        select case (k)
        case (2); fb_d1 = k_e(a)
        case (3); fb_d1 = k_n(2, a)
        case (4); fb_d1 = k_z(a)
        case (5); fb_d1 = k_s(a)
        case (6); fb_d1 = k_r(a)
        case default; fb_d1 = -9
        end select
    end function

    integer(c_int) function fb_ez(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=*), intent(in), optional :: a(3)
        select case (k)
        case (2); fb_ez = k_e(a)
        case (3); fb_ez = k_n(2, a)
        case (4); fb_ez = k_z(a)
        case (5); fb_ez = k_s(a)
        case (6); fb_ez = k_r(a)
        case default; fb_ez = -9
        end select
    end function

    integer(c_int) function fb_zz(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=*), intent(in), optional :: a(*)
        select case (k)
        case (2); fb_zz = k_e(a)
        case (3); fb_zz = k_n(2, a)
        case (4); fb_zz = k_z(a)
        case default; fb_zz = -9
        end select
    end function

    integer(c_int) function fb_dz(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=*), intent(in), optional :: a(:)
        select case (k)
        case (2); fb_dz = k_e(a)
        case (3); fb_dz = k_n(2, a)
        case (4); fb_dz = k_z(a)
        case (5); fb_dz = k_s(a)
        case (6); fb_dz = k_r(a)
        case default; fb_dz = -9
        end select
    end function

    integer(c_int) function fb_ap(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=:), pointer, intent(in), optional :: a(:)
        select case (k)
        case (2); fb_ap = k_e(a)
        case (3); fb_ap = k_n(2, a)
        case (4); fb_ap = k_z(a)
        case (5); fb_ap = k_s(a)
        case (6); fb_ap = k_r(a)
        case default; fb_ap = -9
        end select
    end function

    integer(c_int) function fb_aa(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=:), allocatable, intent(in), optional :: a(:)
        select case (k)
        case (2); fb_aa = k_e(a)
        case (3); fb_aa = k_n(2, a)
        case (4); fb_aa = k_z(a)
        case (5); fb_aa = k_s(a)
        case (6); fb_aa = k_r(a)
        case default; fb_aa = -9
        end select
    end function

    integer(c_int) function fp_s1(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=1), intent(in), optional :: a
        select case (k)
        case (1); fp_s1 = k_sc(a)
        case (6); fp_s1 = k_r(a)
        case default; fp_s1 = -9
        end select
    end function

    integer(c_int) function fp_sz(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=*), intent(in), optional :: a
        select case (k)
        case (1); fp_sz = k_sc(a)
        case (6); fp_sz = k_r(a)
        case default; fp_sz = -9
        end select
    end function

    integer(c_int) function fp_sp(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=:), pointer, intent(in), optional :: a
        select case (k)
        case (1); fp_sp = k_sc(a)
        case (6); fp_sp = k_r(a)
        case (7); fp_sp = k_dp(a)
        case default; fp_sp = -9
        end select
    end function

    integer(c_int) function fp_sa(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=:), allocatable, intent(in), optional :: a
        select case (k)
        case (1); fp_sa = k_sc(a)
        case (6); fp_sa = k_r(a)
        case (8); fp_sa = k_da(a)
        case default; fp_sa = -9
        end select
    end function

    integer(c_int) function fp_e1(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=1), intent(in), optional :: a(3)
        select case (k)
        case (2); fp_e1 = k_e(a)
        case (3); fp_e1 = k_n(2, a)
        case (4); fp_e1 = k_z(a)
        case (5); fp_e1 = k_s(a)
        case (6); fp_e1 = k_r(a)
        case default; fp_e1 = -9
        end select
    end function

    integer(c_int) function fp_z1(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=1), intent(in), optional :: a(*)
        select case (k)
        case (2); fp_z1 = k_e(a)
        case (3); fp_z1 = k_n(2, a)
        case (4); fp_z1 = k_z(a)
        case default; fp_z1 = -9
        end select
    end function

    integer(c_int) function fp_d1(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=1), intent(in), optional :: a(:)
        select case (k)
        case (2); fp_d1 = k_e(a)
        case (3); fp_d1 = k_n(2, a)
        case (4); fp_d1 = k_z(a)
        case (5); fp_d1 = k_s(a)
        case (6); fp_d1 = k_r(a)
        case default; fp_d1 = -9
        end select
    end function

    integer(c_int) function fp_ez(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=*), intent(in), optional :: a(3)
        select case (k)
        case (2); fp_ez = k_e(a)
        case (3); fp_ez = k_n(2, a)
        case (4); fp_ez = k_z(a)
        case (5); fp_ez = k_s(a)
        case (6); fp_ez = k_r(a)
        case default; fp_ez = -9
        end select
    end function

    integer(c_int) function fp_zz(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=*), intent(in), optional :: a(*)
        select case (k)
        case (2); fp_zz = k_e(a)
        case (3); fp_zz = k_n(2, a)
        case (4); fp_zz = k_z(a)
        case default; fp_zz = -9
        end select
    end function

    integer(c_int) function fp_dz(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=*), intent(in), optional :: a(:)
        select case (k)
        case (2); fp_dz = k_e(a)
        case (3); fp_dz = k_n(2, a)
        case (4); fp_dz = k_z(a)
        case (5); fp_dz = k_s(a)
        case (6); fp_dz = k_r(a)
        case default; fp_dz = -9
        end select
    end function

    integer(c_int) function fp_ap(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=:), pointer, intent(in), optional :: a(:)
        select case (k)
        case (2); fp_ap = k_e(a)
        case (3); fp_ap = k_n(2, a)
        case (4); fp_ap = k_z(a)
        case (5); fp_ap = k_s(a)
        case (6); fp_ap = k_r(a)
        case default; fp_ap = -9
        end select
    end function

    integer(c_int) function fp_aa(k, a)
        integer, intent(in) :: k
        character(kind=c_char, len=:), allocatable, intent(in), optional :: a(:)
        select case (k)
        case (2); fp_aa = k_e(a)
        case (3); fp_aa = k_n(2, a)
        case (4); fp_aa = k_z(a)
        case (5); fp_aa = k_s(a)
        case (6); fp_aa = k_r(a)
        case default; fp_aa = -9
        end select
    end function

    integer(c_int) function fbd_s1(k, a) bind(c)
        integer(c_int), value :: k
        character(len=1), intent(in), optional :: a
        select case (k)
        case (11); fbd_s1 = kd_sc(a)
        case default; fbd_s1 = -9
        end select
    end function

    integer(c_int) function fbd_e1(k, a) bind(c)
        integer(c_int), value :: k
        character(len=1), intent(in), optional :: a(3)
        select case (k)
        case (12); fbd_e1 = kd_e(a)
        case (14); fbd_e1 = kd_z(a)
        case default; fbd_e1 = -9
        end select
    end function

    integer(c_int) function fbd_d1(k, a) bind(c)
        integer(c_int), value :: k
        character(len=1), intent(in), optional :: a(:)
        select case (k)
        case (12); fbd_d1 = kd_e(a)
        case (14); fbd_d1 = kd_z(a)
        case default; fbd_d1 = -9
        end select
    end function

    integer(c_int) function fbd_dz(k, a) bind(c)
        integer(c_int), value :: k
        character(len=*), intent(in), optional :: a(:)
        select case (k)
        case (12); fbd_dz = kd_e(a)
        case (14); fbd_dz = kd_z(a)
        case default; fbd_dz = -9
        end select
    end function

    integer(c_int) function fpd_zz(k, a)
        integer, intent(in) :: k
        character(len=*), intent(in), optional :: a(*)
        select case (k)
        case (12); fpd_zz = kd_e(a)
        case (14); fpd_zz = kd_z(a)
        case default; fpd_zz = -9
        end select
    end function
    integer(c_int) function ki_e(s) bind(c)
        integer(c_int), intent(in), optional :: s(2)
        ki_e = -1
        if (present(s)) ki_e = merge(2, -2, s(1) == 7 .and. s(2) == 8)
    end function

    integer(c_int) function fbi_d(a) bind(c)
        integer(c_int), intent(in), optional :: a(:)
        fbi_d = ki_e(a)
    end function

    ! Callees that change their actual: a strided one goes through a
    ! contiguous copy-in temporary, which must be copied back
    integer(c_int) function km_e(s) bind(c)
        character(kind=c_char, len=*), intent(inout), optional :: s(3)
        km_e = -1
        if (.not. present(s)) return
        km_e = merge(len(s), -2, s(1)(1:1) == "x" .and. &
            s(2)(1:1) == "y" .and. s(3)(1:1) == "z")
        s(2)(1:1) = "Y"
        s(3) = "zzzz"
    end function

    integer(c_int) function km_z(s) bind(c)
        character(kind=c_char, len=*), intent(inout), optional :: s(*)
        km_z = -1
        if (.not. present(s)) return
        km_z = merge(len(s), -2, s(1)(1:1) == "x" .and. &
            s(2)(1:1) == "y" .and. s(3)(1:1) == "z")
        s(2)(1:1) = "Y"
        s(3) = "zzzz"
    end function

    integer(c_int) function fb_dm(k, a) bind(c)
        integer(c_int), value :: k
        character(kind=c_char, len=*), intent(inout), optional :: a(:)
        select case (k)
        case (2); fb_dm = km_e(a)
        case (4); fb_dm = km_z(a)
        case default; fb_dm = -9
        end select
    end function

    integer(c_int) function kim_e(s) bind(c)
        integer(c_int), intent(inout), optional :: s(3)
        kim_e = -1
        if (.not. present(s)) return
        kim_e = sum(s)
        s = s + 1
    end function

    integer(c_int) function kio_z(s) bind(c)
        integer(c_int), intent(out), optional :: s(*)
        kio_z = -1
        if (.not. present(s)) return
        kio_z = 3
        s(1:3) = [4, 5, 6]
    end function

    integer(c_int) function fbi_m(k, a) bind(c)
        integer(c_int), value :: k
        integer(c_int), intent(inout), optional :: a(:)
        select case (k)
        case (2); fbi_m = kim_e(a)
        case (4); fbi_m = kio_z(a)
        case default; fbi_m = -9
        end select
    end function

    subroutine chk(got, expected, what, k)
        integer(c_int), intent(in) :: got
        integer, intent(in) :: expected, k
        character(len=*), intent(in) :: what
        if (got /= expected) then
            print "(a,a,i0,a,i0,a,i0)", what, " k=", k, ": got ", got, &
                ", expected ", expected
            nfail = nfail + 1
        end if
    end subroutine
end module

program bindc_char_optional_matrix_01
    use bindc_char_optional_matrix_01_m
    implicit none
    ! Callees of a scalar, an array and an assumed-size array actual
    integer, parameter :: ks(2) = [1, 6], ka(5) = [2, 3, 4, 5, 6], &
        kz(3) = [2, 3, 4], kd(2) = [12, 14]
    character(kind=c_char, len=1) :: c0 = "x", c1(3) = ["x", "y", "z"]
    character(kind=c_char, len=4) :: s4 = "xyzw"
    character(kind=c_char, len=4), target :: t4(3) = ["xbcd", "yfgh", "zjkl"]
    character(kind=c_char, len=4), target :: s4t = "xyzw"
    character(len=1) :: dc0 = "x", dc1(3) = ["x", "y", "z"]
    character(len=4) :: dt4(3) = ["xbcd", "yfgh", "zjkl"]
    character(kind=c_char, len=:), pointer :: psp, pap(:)
    character(kind=c_char, len=:), allocatable :: psa, paa(:)
    integer(c_int) :: i3(3) = [7, 8, 9], i6(6)
    character(kind=c_char, len=4) :: t6(6)
    integer :: j, k

    ! Omitted, and present, actuals
    call chk(k_sc(), -1, "k_sc", 1)
    call chk(k_e(), -1, "k_e", 2)
    call chk(k_n(2), -1, "k_n", 3)
    call chk(k_z(), -1, "k_z", 4)
    call chk(k_s(), -1, "k_s", 5)
    call chk(k_r(), -1, "k_r", 6)
    call chk(k_dp(), -1, "k_dp", 7)
    call chk(k_da(), -1, "k_da", 8)
    call chk(kd_sc(), -1, "kd_sc", 11)
    call chk(kd_e(), -1, "kd_e", 12)
    call chk(kd_z(), -1, "kd_z", 14)
    call chk(k_sc(s4), 4, "k_sc", 1)
    call chk(k_e(t4), 4, "k_e", 2)
    call chk(k_n(2, t4), 4, "k_n", 3)
    call chk(k_z(t4), 4, "k_z", 4)
    call chk(k_s(t4), 4, "k_s", 5)
    call chk(k_r(t4), 4, "k_r", 6)
    call chk(k_r(s4), 4, "k_r", 6)
    call chk(kd_sc(dc0), 1, "kd_sc", 11)
    call chk(kd_e(dt4), 4, "kd_e", 12)
    call chk(kd_z(dt4), 4, "kd_z", 14)

    ! A disassociated pointer actual of a dummy that is not a pointer is
    ! absent. GFortran 15 takes it for present, or crashes.
#ifndef __GFORTRAN__
    nullify(psp, pap)
    call chk(k_sc(psp), -1, "k_sc", 1)
    call chk(k_e(pap), -1, "k_e", 2)
    call chk(k_n(2, pap), -1, "k_n", 3)
    call chk(k_z(pap), -1, "k_z", 4)
    call chk(k_s(pap), -1, "k_s", 5)
    call chk(k_r(pap), -1, "k_r", 6)
    call chk(k_r(psp), -1, "k_r", 6)
#endif
    ! An unallocated allocatable actual is not checked because of the false
    ! unallocated error of #19814

    ! Forwarded scalars
    do j = 1, size(ks)
        k = ks(j)
        ! A bind(c) len=1 scalar dummy passed to s(..) crashes the compiler
        ! (#19820)
        if (k /= 6) then
            call chk(fb_s1(k), -1, "fb_s1", k)
            call chk(fb_s1(k, c0), 1, "fb_s1", k)
        end if
        call chk(fp_s1(k), -1, "fp_s1", k)
        call chk(fp_s1(k, c0), 1, "fp_s1", k)
        call chk(fb_sz(k), -1, "fb_sz", k)
        call chk(fb_sz(k, s4), 4, "fb_sz", k)
        call chk(fp_sz(k), -1, "fp_sz", k)
        call chk(fp_sz(k, s4), 4, "fp_sz", k)
    end do
    call chk(fbd_s1(11), -1, "fbd_s1", 11)
    call chk(fbd_s1(11, dc0), 1, "fbd_s1", 11)

    ! Forwarded len=: pointer and allocatable scalars
    do j = 1, size(ks) + 1
        k = 7
        if (j <= size(ks)) k = ks(j)
        nullify(psp)
        call chk(fb_sp(k), -1, "fb_sp", k)
        ! A pointer dummy that is itself optional, forwarded absent from a
        ! procedure that is not bind(c), is #19799
        if (k /= 7) call chk(fp_sp(k), -1, "fp_sp", k)
        psp => s4t
        call chk(fb_sp(k, psp), 4, "fb_sp", k)
        call chk(fp_sp(k, psp), 4, "fp_sp", k)
#ifndef __GFORTRAN__
        ! GFortran 15 takes a disassociated pointer dummy for absent, and
        ! a disassociated pointer actual of other dummies for present
        nullify(psp)
        call chk(fb_sp(k, psp), merge(-3, -1, k == 7), "fb_sp", k)
        call chk(fp_sp(k, psp), merge(-3, -1, k == 7), "fp_sp", k)
#endif
    end do
    psa = "xyzw"
    do j = 1, size(ks) + 1
        k = 8
        if (j <= size(ks)) k = ks(j)
        ! An absent allocatable dummy is an unallocated actual of a dummy
        ! that is not allocatable (#19814). Forwarded from a procedure that
        ! is not bind(c), an absent allocatable dummy that is itself
        ! optional is #19799.
        if (k == 8) call chk(fb_sa(k), -1, "fb_sa", k)
        call chk(fb_sa(k, psa), 4, "fb_sa", k)
        call chk(fp_sa(k, psa), 4, "fp_sa", k)
    end do

    ! Forwarded arrays
    pap => t4
    allocate(character(len=4) :: paa(3))
    paa = t4
    do j = 1, size(ka)
        k = ka(j)
        call chk(fb_e1(k), -1, "fb_e1", k)
        call chk(fb_e1(k, c1), 1, "fb_e1", k)
        call chk(fp_e1(k), -1, "fp_e1", k)
        call chk(fp_e1(k, c1), 1, "fp_e1", k)
        call chk(fb_d1(k), -1, "fb_d1", k)
        call chk(fb_d1(k, c1), 1, "fb_d1", k)
        call chk(fp_d1(k), -1, "fp_d1", k)
        call chk(fp_d1(k, c1), 1, "fp_d1", k)
        call chk(fb_ez(k), -1, "fb_ez", k)
        call chk(fb_ez(k, t4), 4, "fb_ez", k)
        call chk(fp_ez(k), -1, "fp_ez", k)
        call chk(fp_ez(k, t4), 4, "fp_ez", k)
        call chk(fb_dz(k), -1, "fb_dz", k)
        call chk(fb_dz(k, t4), 4, "fb_dz", k)
        call chk(fp_dz(k), -1, "fp_dz", k)
        call chk(fp_dz(k, t4), 4, "fp_dz", k)
        ! An absent pointer or allocatable array dummy of a bind(c)
        ! procedure crashes on entry (#17754), and one of another procedure
        ! is an unallocated actual of a dummy that is not allocatable
        ! (#19814)
        call chk(fb_ap(k, pap), 4, "fb_ap", k)
        call chk(fp_ap(k), -1, "fp_ap", k)
        call chk(fp_ap(k, pap), 4, "fp_ap", k)
        call chk(fb_aa(k, paa), 4, "fb_aa", k)
        call chk(fp_aa(k, paa), 4, "fp_aa", k)
#ifndef __GFORTRAN__
        ! GFortran 15 takes a disassociated pointer for present, or crashes
        nullify(pap)
        call chk(fb_ap(k, pap), -1, "fb_ap", k)
        call chk(fp_ap(k, pap), -1, "fp_ap", k)
        pap => t4
#endif
    end do
    do j = 1, size(kz)
        k = kz(j)
        call chk(fb_z1(k), -1, "fb_z1", k)
        call chk(fb_z1(k, c1), 1, "fb_z1", k)
        call chk(fb_zz(k), -1, "fb_zz", k)
        call chk(fb_zz(k, t4), 4, "fb_zz", k)
        ! An absent assumed-size dummy forwarded from a procedure that is not
        ! bind(c) is passed as present (#17548)
        call chk(fp_z1(k, c1), 1, "fp_z1", k)
        call chk(fp_zz(k, t4), 4, "fp_zz", k)
    end do
    do j = 1, size(kd)
        k = kd(j)
        call chk(fbd_e1(k), -1, "fbd_e1", k)
        call chk(fbd_e1(k, dc1), 1, "fbd_e1", k)
        call chk(fbd_d1(k), -1, "fbd_d1", k)
        call chk(fbd_d1(k, dc1), 1, "fbd_d1", k)
        call chk(fbd_dz(k), -1, "fbd_dz", k)
        call chk(fbd_dz(k, dt4), 4, "fbd_dz", k)
        ! #17548
        call chk(fpd_zz(k, dt4), 4, "fpd_zz", k)
    end do

    ! The same for an integer array
    call chk(fbi_d(), -1, "fbi_d", 2)
    call chk(fbi_d(i3), 2, "fbi_d", 2)

    ! Forwarded to intent(inout) and intent(out) dummies, absent, and
    ! present with a strided or a contiguous actual that they change
    do j = 1, 2
        k = merge(2, 4, j == 1)
        call chk(fb_dm(k), -1, "fb_dm", k)
        t6 = ["xbcd", "qqqq", "yfgh", "qqqq", "zjkl", "qqqq"]
        call chk(fb_dm(k, t6(1:5:2)), 4, "fb_dm", k)
        call chk(merge(1, 0, t6(1) == "xbcd" .and. t6(2) == "qqqq" .and. &
            t6(3) == "Yfgh" .and. t6(4) == "qqqq" .and. &
            t6(5) == "zzzz" .and. t6(6) == "qqqq"), 1, "fb_dm t6", k)
        t6(4:6) = ["xbcd", "yfgh", "zjkl"]
        call chk(fb_dm(k, t6(4:6)), 4, "fb_dm", k)
        call chk(merge(1, 0, t6(4) == "xbcd" .and. t6(5) == "Yfgh" .and. &
            t6(6) == "zzzz"), 1, "fb_dm t6(4:6)", k)
        call chk(fbi_m(k), -1, "fbi_m", k)
        i6 = [1, 0, 2, 0, 3, 0]
        call chk(fbi_m(k, i6(1:5:2)), merge(6, 3, k == 2), "fbi_m", k)
        if (k == 2) then
            call chk(merge(1, 0, all(i6 == [2, 0, 3, 0, 4, 0])), 1, &
                "fbi_m i6", k)
        else
            call chk(merge(1, 0, all(i6 == [4, 0, 5, 0, 6, 0])), 1, &
                "fbi_m i6", k)
        end if
        i6(4:6) = [1, 2, 3]
        call chk(fbi_m(k, i6(4:6)), merge(6, 3, k == 2), "fbi_m", k)
        if (k == 2) then
            call chk(merge(1, 0, all(i6(4:6) == [2, 3, 4])), 1, &
                "fbi_m i6(4:6)", k)
        else
            call chk(merge(1, 0, all(i6(4:6) == [4, 5, 6])), 1, &
                "fbi_m i6(4:6)", k)
        end if
    end do

    if (nfail /= 0) error stop 1
    print *, "ok"
end program
