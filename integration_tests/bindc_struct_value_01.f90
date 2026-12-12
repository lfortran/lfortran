! Interoperable derived types passed by value (VALUE dummies of bind(c)
! procedures) follow the C ABI of the target in both directions: Fortran
! calls C functions taking structures by value, C calls Fortran bind(c)
! procedures with VALUE dummies, and Fortran calls them directly, through a
! procedure pointer and through a dummy procedure. The structures cover the
! argument classes of the x86-64 (System V and Windows) and AArch64 C ABIs.
! A procedure that modifies its VALUE dummy changes only its own copy.
module bindc_struct_value_01_mod
    use iso_c_binding, only: c_int, c_int32_t, c_int64_t, c_short, &
        c_signed_char, c_float, c_double, c_long_long
    implicit none

    type, bind(c) :: s16_t
        real(c_double) :: a, b
    end type
    type, bind(c) :: s24_t
        real(c_double) :: a, b, c
    end type
    type, bind(c) :: s24i_t
        integer(c_int) :: i, j
        real(c_double) :: a, b
    end type
    type, bind(c) :: sif_t
        integer(c_int) :: i
        real(c_float) :: f
    end type
    type, bind(c) :: si4_t
        integer(c_int32_t) :: i
    end type
    type, bind(c) :: s6_t
        integer(c_signed_char) :: a
        integer(c_short) :: b
        integer(c_signed_char) :: c
    end type
    type, bind(c) :: sf3_t
        real(c_float) :: x, y, z
    end type
    type, bind(c) :: sd4_t
        real(c_double) :: a, b, c, d
    end type
    type, bind(c) :: s40_t
        integer(c_int64_t) :: n
        real(c_double) :: a, b, c, d
    end type
    type, bind(c) :: sf2_t
        real(c_float) :: x, y
    end type
    type, bind(c) :: snest_t
        type(sf2_t) :: p
        real(c_float) :: z
    end type
    type, bind(c) :: sarr_t
        real(c_float) :: v(2)
        integer(c_int) :: n
    end type
    type, bind(c) :: sdarr_t
        real(c_double) :: v(3)
    end type
    type, bind(c) :: sfd_t
        real(c_float) :: a, b
        real(c_double) :: c
    end type
    type, bind(c) :: sll_t
        integer(c_long_long) :: x, y
    end type

    type :: holder_t
        type(s24i_t) :: s
        type(s16_t), pointer :: p => null()
    end type

    interface
        real(c_double) function c_s16(s) bind(c)
            import :: c_double, s16_t
            type(s16_t), value :: s
        end function
        real(c_double) function c_s24(s) bind(c)
            import :: c_double, s24_t
            type(s24_t), value :: s
        end function
        real(c_double) function c_s24i(s) bind(c)
            import :: c_double, s24i_t
            type(s24i_t), value :: s
        end function
        real(c_double) function c_sif(s) bind(c)
            import :: c_double, sif_t
            type(sif_t), value :: s
        end function
        real(c_double) function c_si4(s) bind(c)
            import :: c_double, si4_t
            type(si4_t), value :: s
        end function
        real(c_double) function c_s6(s) bind(c)
            import :: c_double, s6_t
            type(s6_t), value :: s
        end function
        real(c_double) function c_sf3(s) bind(c)
            import :: c_double, sf3_t
            type(sf3_t), value :: s
        end function
        real(c_double) function c_sd4(s) bind(c)
            import :: c_double, sd4_t
            type(sd4_t), value :: s
        end function
        real(c_double) function c_s40(s) bind(c)
            import :: c_double, s40_t
            type(s40_t), value :: s
        end function
        real(c_double) function c_snest(s) bind(c)
            import :: c_double, snest_t
            type(snest_t), value :: s
        end function
        real(c_double) function c_sarr(s) bind(c)
            import :: c_double, sarr_t
            type(sarr_t), value :: s
        end function
        real(c_double) function c_sdarr(s) bind(c)
            import :: c_double, sdarr_t
            type(sdarr_t), value :: s
        end function
        real(c_double) function c_sfd(s) bind(c)
            import :: c_double, sfd_t
            type(sfd_t), value :: s
        end function
        integer(c_int) function c_mix(a, x, b, y, z, w, c, v, p, d, q, r, &
                e, t, u, f, g, h) bind(c)
            import :: c_int, c_int64_t, c_double, s16_t, s24i_t, sf3_t, &
                sif_t, s6_t, sd4_t
            integer(c_int), value :: a, c, h
            real(c_double), value :: b, d, f
            integer(c_int64_t), value :: e
            type(s16_t), value :: x, w, v, u
            type(s24i_t), value :: y
            type(sf3_t), value :: z
            type(sif_t), value :: p, q, t
            type(s6_t), value :: r
            type(sd4_t), value :: g
        end function
        integer(c_int) function c_call_fortran() bind(c)
            import :: c_int
        end function
    end interface

    abstract interface
        integer(c_int) function int_fn(i) bind(c)
            import :: c_int
            integer(c_int), value :: i
        end function
    end interface

    interface
        ! The dummy procedure takes an integer register too
        integer(c_int) function c_cb(cb, a, b, c, d, s) bind(c)
            import :: c_int, sll_t, int_fn
            procedure(int_fn) :: cb
            integer(c_int), value :: a, b, c, d
            type(sll_t), value :: s
        end function
        integer(c_int) function c_twice(i) bind(c)
            import :: c_int
            integer(c_int), value :: i
        end function
    end interface

    abstract interface
        real(c_double) function s24_fn(s) bind(c)
            import :: c_double, s24_t
            type(s24_t), value :: s
        end function
        real(c_double) function s16_fn(s) bind(c)
            import :: c_double, s16_t
            type(s16_t), value :: s
        end function
    end interface

contains

    ! Called from C and Fortran: return the checksum the C functions return,
    ! then modify the dummy argument
    real(c_double) function f_s16(s) bind(c)
        type(s16_t), value :: s
        f_s16 = s%a + 2*s%b
        s = s16_t(-1, -1)
    end function
    real(c_double) function f_s24(s) bind(c)
        type(s24_t), value :: s
        f_s24 = s%a + 2*s%b + 3*s%c
        s%a = -1; s%c = -1
    end function
    real(c_double) function f_s24i(s) bind(c)
        type(s24i_t), value :: s
        f_s24i = s%i + 2*s%j + 3*s%a + 4*s%b
        s%i = -1; s%b = -1
    end function
    real(c_double) function f_sif(s) bind(c)
        type(sif_t), value :: s
        f_sif = s%i + 2*s%f
        s%i = -1; s%f = -1
    end function
    real(c_double) function f_si4(s) bind(c)
        type(si4_t), value :: s
        f_si4 = s%i
        s%i = -1
    end function
    real(c_double) function f_s6(s) bind(c)
        type(s6_t), value :: s
        f_s6 = s%a + 2*s%b + 3*s%c
        s%a = -1; s%c = -1
    end function
    real(c_double) function f_sf3(s) bind(c)
        type(sf3_t), value :: s
        f_sf3 = s%x + 2*s%y + 3*s%z
        s%x = -1; s%z = -1
    end function
    real(c_double) function f_sd4(s) bind(c)
        type(sd4_t), value :: s
        f_sd4 = s%a + 2*s%b + 3*s%c + 4*s%d
        s%a = -1; s%d = -1
    end function
    real(c_double) function f_s40(s) bind(c)
        type(s40_t), value :: s
        f_s40 = s%n + 2*s%a + 3*s%b + 4*s%c + 5*s%d
        s%n = -1; s%d = -1
    end function
    real(c_double) function f_snest(s) bind(c)
        type(snest_t), value :: s
        f_snest = s%p%x + 2*s%p%y + 3*s%z
        s%p%x = -1; s%z = -1
    end function
    real(c_double) function f_sarr(s) bind(c)
        type(sarr_t), value :: s
        f_sarr = s%v(1) + 2*s%v(2) + 3*s%n
        s%v(1) = -1; s%n = -1
    end function
    real(c_double) function f_sdarr(s) bind(c)
        type(sdarr_t), value :: s
        f_sdarr = s%v(1) + 2*s%v(2) + 3*s%v(3)
        s%v(1) = -1; s%v(3) = -1
    end function
    real(c_double) function f_sfd(s) bind(c)
        type(sfd_t), value :: s
        f_sfd = s%a + 2*s%b + 3*s%c
        s%a = -1; s%c = -1
    end function

    ! The values c_mix checks, received from C or Fortran
    integer(c_int) function f_mix(a, x, b, y, z, w, c, v, p, d, q, r, &
            e, t, u, f, g, h) bind(c)
        integer(c_int), value :: a, c, h
        real(c_double), value :: b, d, f
        integer(c_int64_t), value :: e
        type(s16_t), value :: x, w, v, u
        type(s24i_t), value :: y
        type(sf3_t), value :: z
        type(sif_t), value :: p, q, t
        type(s6_t), value :: r
        type(sd4_t), value :: g
        integer(c_int) :: n
        n = 0
        if (a /= 1) n = n + 1
        if (x%a /= 2 .or. x%b /= 3) n = n + 1
        if (b /= 4) n = n + 1
        if (y%i /= 5 .or. y%j /= 6 .or. y%a /= 7 .or. y%b /= 8) n = n + 1
        if (z%x /= 9 .or. z%y /= 10 .or. z%z /= 11) n = n + 1
        if (w%a /= 12 .or. w%b /= 13) n = n + 1
        if (c /= 14) n = n + 1
        if (v%a /= 15 .or. v%b /= 16) n = n + 1
        if (p%i /= 17 .or. p%f /= 18) n = n + 1
        if (d /= 19) n = n + 1
        if (q%i /= 20 .or. q%f /= 21) n = n + 1
        if (r%a /= 22 .or. r%b /= 23 .or. r%c /= 24) n = n + 1
        if (e /= 25) n = n + 1
        if (t%i /= 26 .or. t%f /= 27) n = n + 1
        if (u%a /= 28 .or. u%b /= 29) n = n + 1
        if (f /= 30) n = n + 1
        if (g%a /= 31 .or. g%b /= 32 .or. g%c /= 33 .or. g%d /= 34) n = n + 1
        if (h /= 35) n = n + 1
        x%a = -1; y%i = -1; g%d = -1; u%b = -1
        f_mix = n
    end function

    ! The values c_cb checks, received from C or Fortran
    integer(c_int) function f_cb(cb, a, b, c, d, s) bind(c)
        procedure(int_fn) :: cb
        integer(c_int), value :: a, b, c, d
        type(sll_t), value :: s
        integer(c_int) :: n
        n = 0
        if (cb(7) /= 14) n = n + 1
        if (a /= 1 .or. b /= 2 .or. c /= 3 .or. d /= 4) n = n + 1
        if (s%x /= 5 .or. s%y /= 6) n = n + 1
        s%x = -1
        f_cb = n
    end function

    integer(c_int) function twice(i) bind(c)
        integer(c_int), value :: i
        twice = 2*i
    end function

    ! A VALUE dummy passed on by value to C and to Fortran
    real(c_double) function forward_s24i(s) bind(c)
        type(s24i_t), value :: s
        forward_s24i = c_s24i(s) + f_s24i(s)
        if (s%i /= 1 .or. s%b /= 4) error stop 90
    end function

    ! Dummy arguments that are pointers or passed by reference
    real(c_double) function from_dummies(p, s, r) result(res)
        type(s16_t), pointer, intent(in) :: p
        type(s24_t), intent(in) :: s
        type(sd4_t), intent(inout) :: r
        res = c_s16(p) + c_s24(s) + c_sd4(r) + f_s16(p) + f_s24(s) + f_sd4(r)
    end function

    real(c_double) function through_dummy(fn, s) result(res)
        procedure(s24_fn) :: fn
        type(s24_t), intent(in) :: s
        res = fn(s)
    end function
end module

program bindc_struct_value_01
    use bindc_struct_value_01_mod
    implicit none
    type(s16_t), target :: s16, s16arr(3)
    type(s16_t), pointer :: p16
    type(s24_t) :: s24
    type(s24i_t) :: s24i
    type(sif_t) :: sif
    type(si4_t) :: si4
    type(s6_t) :: s6
    type(sf3_t) :: sf3
    type(sd4_t) :: sd4
    type(s40_t) :: s40
    type(snest_t) :: snest
    type(sarr_t) :: sarr
    type(sdarr_t) :: sdarr
    type(sfd_t) :: sfd
    type(holder_t) :: h
    type(holder_t), pointer :: hp
    type(sll_t) :: sll
    procedure(s24_fn), pointer :: fp24
    procedure(s16_fn), pointer :: fp16

    s16 = s16_t(1, 2)
    s24 = s24_t(1, 2, 3)
    s24i = s24i_t(1, 2, 3, 4)
    sif = sif_t(1, 2)
    si4 = si4_t(7)
    s6 = s6_t(1_c_signed_char, 2_c_short, 3_c_signed_char)
    sf3 = sf3_t(1, 2, 3)
    sd4 = sd4_t(1, 2, 3, 4)
    s40 = s40_t(1, 2, 3, 4, 5)
    snest = snest_t(sf2_t(1, 2), 3)
    sarr = sarr_t([1, 2], 3)
    sdarr = sdarr_t([1, 2, 3])
    sfd = sfd_t(1, 2, 3)

    ! Structure constructors
    if (c_s16(s16_t(1, 2)) /= 5) error stop 1
    if (c_s24(s24_t(1, 2, 3)) /= 14) error stop 2
    if (c_s24i(s24i_t(1, 2, 3, 4)) /= 30) error stop 3
    if (c_sif(sif_t(1, 2)) /= 5) error stop 4
    if (c_si4(si4_t(7)) /= 7) error stop 5
    if (c_sd4(sd4_t(1, 2, 3, 4)) /= 30) error stop 6

    ! Variables, to C
    if (c_s16(s16) /= 5) error stop 11
    if (c_s24(s24) /= 14) error stop 12
    if (c_s24i(s24i) /= 30) error stop 13
    if (c_sif(sif) /= 5) error stop 14
    if (c_si4(si4) /= 7) error stop 15
    if (c_s6(s6) /= 14) error stop 16
    if (c_sf3(sf3) /= 14) error stop 17
    if (c_sd4(sd4) /= 30) error stop 18
    if (c_s40(s40) /= 55) error stop 19
    if (c_snest(snest) /= 14) error stop 20
    if (c_sarr(sarr) /= 14) error stop 21
    if (c_sdarr(sdarr) /= 14) error stop 22
    if (c_sfd(sfd) /= 14) error stop 23

    ! Variables, to Fortran bind(c) procedures that modify their copy
    if (f_s16(s16) /= 5) error stop 31
    if (f_s24(s24) /= 14) error stop 32
    if (f_s24i(s24i) /= 30) error stop 33
    if (f_sif(sif) /= 5) error stop 34
    if (f_si4(si4) /= 7) error stop 35
    if (f_s6(s6) /= 14) error stop 36
    if (f_sf3(sf3) /= 14) error stop 37
    if (f_sd4(sd4) /= 30) error stop 38
    if (f_s40(s40) /= 55) error stop 39
    if (f_snest(snest) /= 14) error stop 40
    if (f_sarr(sarr) /= 14) error stop 41
    if (f_sdarr(sdarr) /= 14) error stop 42
    if (f_sfd(sfd) /= 14) error stop 43
    if (s16%a /= 1 .or. s16%b /= 2) error stop 44
    if (s24%a /= 1 .or. s24%c /= 3) error stop 45
    if (s24i%i /= 1 .or. s24i%b /= 4) error stop 46
    if (sif%i /= 1 .or. sif%f /= 2) error stop 47
    if (si4%i /= 7) error stop 48
    if (s6%a /= 1 .or. s6%c /= 3) error stop 49
    if (sf3%x /= 1 .or. sf3%z /= 3) error stop 50
    if (sd4%a /= 1 .or. sd4%d /= 4) error stop 51
    if (s40%n /= 1 .or. s40%d /= 5) error stop 52
    if (snest%p%x /= 1 .or. snest%z /= 3) error stop 53
    if (sarr%v(1) /= 1 .or. sarr%n /= 3) error stop 54
    if (sdarr%v(1) /= 1 .or. sdarr%v(3) /= 3) error stop 55
    if (sfd%a /= 1 .or. sfd%c /= 3) error stop 56

    ! Components, pointer components, array elements and pointers
    h%s = s24i
    h%p => s16
    allocate(hp)
    hp%s = s24i_t(1, 2, 3, 4)
    hp%p => s16
    s16arr(1) = s16_t(10, 20)
    s16arr(2) = s16_t(1, 2)
    s16arr(3) = s16_t(30, 40)
    p16 => s16arr(2)
    if (c_s24i(h%s) /= 30) error stop 61
    if (f_s24i(h%s) /= 30) error stop 62
    if (c_s16(h%p) /= 5) error stop 63
    if (f_s16(h%p) /= 5) error stop 64
    if (c_s24i(hp%s) /= 30) error stop 65
    if (f_s24i(hp%s) /= 30) error stop 66
    if (c_s16(hp%p) /= 5) error stop 67
    if (c_s16(s16arr(2)) /= 5) error stop 68
    if (f_s16(s16arr(2)) /= 5) error stop 69
    if (c_s16(p16) /= 5) error stop 70
    if (f_s16(p16) /= 5) error stop 71
    if (h%s%i /= 1 .or. hp%s%b /= 4) error stop 72
    if (s16%a /= 1 .or. s16arr(2)%b /= 2 .or. s16arr(3)%a /= 30) error stop 73
    if (forward_s24i(s24i) /= 60) error stop 74
    if (from_dummies(p16, s24, sd4) /= 98) error stop 75
    if (sd4%a /= 1 .or. sd4%d /= 4) error stop 76
    deallocate(hp)

    ! Procedure pointers and dummy procedures
    fp24 => c_s24
    if (fp24(s24) /= 14) error stop 81
    fp24 => f_s24
    if (fp24(s24) /= 14) error stop 82
    if (s24%a /= 1 .or. s24%c /= 3) error stop 83
    fp16 => c_s16
    if (fp16(s16) /= 5) error stop 84
    fp16 => f_s16
    if (fp16(s16) /= 5) error stop 85
    if (through_dummy(c_s24, s24) /= 14) error stop 86
    if (through_dummy(f_s24, s24) /= 14) error stop 87
    if (s24%a /= 1 .or. s24%c /= 3) error stop 88

    ! Many arguments: the registers run out part way
    if (c_mix(1, s16_t(2, 3), 4.0_c_double, s24i_t(5, 6, 7, 8), &
        sf3_t(9, 10, 11), s16_t(12, 13), 14, s16_t(15, 16), sif_t(17, 18), &
        19.0_c_double, sif_t(20, 21), &
        s6_t(22_c_signed_char, 23_c_short, 24_c_signed_char), &
        25_c_int64_t, sif_t(26, 27), s16_t(28, 29), 30.0_c_double, &
        sd4_t(31, 32, 33, 34), 35) /= 0) error stop 91
    if (f_mix(1, s16_t(2, 3), 4.0_c_double, s24i_t(5, 6, 7, 8), &
        sf3_t(9, 10, 11), s16_t(12, 13), 14, s16_t(15, 16), sif_t(17, 18), &
        19.0_c_double, sif_t(20, 21), &
        s6_t(22_c_signed_char, 23_c_short, 24_c_signed_char), &
        25_c_int64_t, sif_t(26, 27), s16_t(28, 29), 30.0_c_double, &
        sd4_t(31, 32, 33, 34), 35) /= 0) error stop 92

    ! A dummy procedure before the structure takes a register too
    sll = sll_t(5, 6)
    if (c_cb(twice, 1, 2, 3, 4, sll) /= 0) error stop 94
    if (c_cb(c_twice, 1, 2, 3, 4, sll_t(5, 6)) /= 0) error stop 95
    if (f_cb(twice, 1, 2, 3, 4, sll) /= 0) error stop 96
    if (f_cb(c_twice, 1, 2, 3, 4, sll_t(5, 6)) /= 0) error stop 97
    if (sll%x /= 5 .or. sll%y /= 6) error stop 98

    ! C calls the Fortran procedures
    if (c_call_fortran() /= 0) error stop 93
    print *, "ok"
end program
