! Interoperable derived types returned by value from bind(c) functions
! follow the C ABI of the target in both directions: Fortran calls C
! functions returning structs, C calls Fortran bind(c) functions returning
! structs, and Fortran calls them directly, through a procedure pointer,
! through a dummy procedure, as a nested argument, and in ASSOCIATE.
module bindc_struct_return_01_mod
    use iso_c_binding, only: c_int, c_int32_t, c_int64_t, c_short, &
        c_signed_char, c_float, c_double, c_ptr, c_null_ptr, c_loc, &
        c_associated, c_funptr, c_funloc, c_f_procpointer
    implicit none

    integer(c_int), bind(c, name="bsr01_banana"), target :: bsr01_banana(2)
    integer(c_int) :: bsr01_call_count = 0_c_int

    type, bind(c) :: sptr_t
        type(c_ptr) :: p = c_null_ptr
    end type
    type, bind(c) :: si1_t
        integer(c_signed_char) :: a
    end type
    type, bind(c) :: si2_t
        integer(c_short) :: a
    end type
    type, bind(c) :: s3_t
        integer(c_signed_char) :: a, b, c
    end type
    type, bind(c) :: si4_t
        integer(c_int32_t) :: a
    end type
    type, bind(c) :: s6_t
        integer(c_signed_char) :: a
        integer(c_short) :: b
        integer(c_signed_char) :: c
    end type
    type, bind(c) :: si8_t
        integer(c_int64_t) :: a
    end type
    type, bind(c) :: sif_t
        integer(c_int32_t) :: i
        real(c_float) :: f
    end type
    type, bind(c) :: sf1_t
        real(c_float) :: a
    end type
    type, bind(c) :: sf2_t
        real(c_float) :: x, y
    end type
    type, bind(c) :: sf3_t
        real(c_float) :: x, y, z
    end type
    type, bind(c) :: srect_t
        type(sf2_t) :: o
        real(c_float) :: w, h
    end type
    type, bind(c) :: sf5_t
        real(c_float) :: a, b, c, d, e
    end type
    type, bind(c) :: sd1_t
        real(c_double) :: a
    end type
    type, bind(c) :: sd2_t
        real(c_double) :: a, b
    end type
    type, bind(c) :: sd3_t
        real(c_double) :: v(3)
    end type
    type, bind(c) :: sd4_t
        real(c_double) :: a, b, c, d
    end type
    type, bind(c) :: sd5_t
        real(c_double) :: a, b, c, d, e
    end type
    type, bind(c) :: si3_t
        integer(c_int32_t) :: a, b, c
    end type
    type, bind(c) :: sdi_t
        real(c_double) :: a
        integer(c_int32_t) :: b
    end type
    type, bind(c) :: sid_t
        integer(c_int32_t) :: a
        real(c_double) :: b
    end type
    type, bind(c) :: sfd_t
        real(c_float) :: a, b
        real(c_double) :: c
    end type
    type, bind(c) :: sll2_t
        integer(c_int64_t) :: a, b
    end type
    type, bind(c) :: sll3_t
        integer(c_int64_t) :: a, b, c
    end type
    type, bind(c) :: sll3_alt_t
        integer(c_int64_t) :: x, y, z
    end type

    interface
        type(sptr_t) function bsr01_c_ptr(idx, ofs) bind(c)
            import :: sptr_t, c_int
            integer(c_int), value :: idx, ofs
        end function
        type(si1_t) function bsr01_c_i1(a) bind(c)
            import :: si1_t, c_signed_char
            integer(c_signed_char), value :: a
        end function
        type(si2_t) function bsr01_c_i2(a) bind(c)
            import :: si2_t, c_short
            integer(c_short), value :: a
        end function
        type(s3_t) function bsr01_c_s3(a, b, c) bind(c)
            import :: s3_t, c_signed_char
            integer(c_signed_char), value :: a, b, c
        end function
        type(si4_t) function bsr01_c_i4(a) bind(c)
            import :: si4_t, c_int32_t
            integer(c_int32_t), value :: a
        end function
        type(s6_t) function bsr01_c_s6(a, b, c) bind(c)
            import :: s6_t, c_signed_char, c_short
            integer(c_signed_char), value :: a, c
            integer(c_short), value :: b
        end function
        type(si8_t) function bsr01_c_i8(a) bind(c)
            import :: si8_t, c_int64_t
            integer(c_int64_t), value :: a
        end function
        type(sif_t) function bsr01_c_if(i, f) bind(c)
            import :: sif_t, c_int32_t, c_float
            integer(c_int32_t), value :: i
            real(c_float), value :: f
        end function
        type(sf1_t) function bsr01_c_f1(a) bind(c)
            import :: sf1_t, c_float
            real(c_float), value :: a
        end function
        type(sf2_t) function bsr01_c_f2(x, y) bind(c)
            import :: sf2_t, c_float
            real(c_float), value :: x, y
        end function
        type(sf3_t) function bsr01_c_f3(x, y, z) bind(c)
            import :: sf3_t, c_float
            real(c_float), value :: x, y, z
        end function
        type(srect_t) function bsr01_c_rect(ox, oy, w, h) bind(c)
            import :: srect_t, c_float
            real(c_float), value :: ox, oy, w, h
        end function
        type(sf5_t) function bsr01_c_f5(a, b, c, d, e) bind(c)
            import :: sf5_t, c_float
            real(c_float), value :: a, b, c, d, e
        end function
        type(sd1_t) function bsr01_c_d1(a) bind(c)
            import :: sd1_t, c_double
            real(c_double), value :: a
        end function
        type(sd2_t) function bsr01_c_d2(a, b) bind(c)
            import :: sd2_t, c_double
            real(c_double), value :: a, b
        end function
        type(sd3_t) function bsr01_c_d3(a, b, c) bind(c)
            import :: sd3_t, c_double
            real(c_double), value :: a, b, c
        end function
        type(sd4_t) function bsr01_c_d4(a, b, c, d) bind(c)
            import :: sd4_t, c_double
            real(c_double), value :: a, b, c, d
        end function
        type(sd5_t) function bsr01_c_d5(a, b, c, d, e) bind(c)
            import :: sd5_t, c_double
            real(c_double), value :: a, b, c, d, e
        end function
        type(si3_t) function bsr01_c_i3(a, b, c) bind(c)
            import :: si3_t, c_int32_t
            integer(c_int32_t), value :: a, b, c
        end function
        type(sdi_t) function bsr01_c_di(a, b) bind(c)
            import :: sdi_t, c_double, c_int32_t
            real(c_double), value :: a
            integer(c_int32_t), value :: b
        end function
        type(sid_t) function bsr01_c_id(a, b) bind(c)
            import :: sid_t, c_int32_t, c_double
            integer(c_int32_t), value :: a
            real(c_double), value :: b
        end function
        type(sfd_t) function bsr01_c_fd(a, b, c) bind(c)
            import :: sfd_t, c_float, c_double
            real(c_float), value :: a, b
            real(c_double), value :: c
        end function
        type(sll2_t) function bsr01_c_ll2(a, b) bind(c)
            import :: sll2_t, c_int64_t
            integer(c_int64_t), value :: a, b
        end function
        type(sll3_t) function bsr01_c_ll3(a, b, c) bind(c)
            import :: sll3_t, c_int64_t
            integer(c_int64_t), value :: a, b, c
        end function
        type(sf2_t) function bsr01_c_add_f2(a, b) bind(c)
            import :: sf2_t
            type(sf2_t), value :: a, b
        end function
        type(sll3_t) function bsr01_c_sret_with_val(a, b, c, d, s) bind(c)
            import :: sll3_t, sll2_t, c_int
            integer(c_int), value :: a, b, c, d
            type(sll2_t), value :: s
        end function
        integer(c_int) function bsr01_c_call_fortran() bind(c)
            import :: c_int
        end function
    end interface

    abstract interface
        type(sptr_t) function ptr_fn_t(idx, ofs) bind(c)
            import :: sptr_t, c_int
            integer(c_int), value :: idx, ofs
        end function
        type(sll3_t) function ll3_fn_t(a, b, c) bind(c)
            import :: sll3_t, c_int64_t
            integer(c_int64_t), value :: a, b, c
        end function
    end interface

    type :: fn_holder_t
        procedure(ptr_fn_t), pointer, nopass :: pfn => null()
        procedure(ll3_fn_t), pointer, nopass :: lfn => null()
    end type

contains

    type(sptr_t) function bsr01_f_ptr(idx, ofs) bind(c, name="bsr01_f_ptr")
        integer(c_int), value :: idx, ofs
        bsr01_f_ptr%p = c_loc(bsr01_banana(idx - ofs + 1))
    end function

    type(si1_t) function bsr01_f_i1(a) bind(c, name="bsr01_f_i1")
        integer(c_signed_char), value :: a
        bsr01_f_i1%a = a
    end function

    type(s3_t) function bsr01_f_s3(a, b, c) bind(c, name="bsr01_f_s3")
        integer(c_signed_char), value :: a, b, c
        bsr01_f_s3%a = a
        bsr01_f_s3%b = b
        bsr01_f_s3%c = c
    end function

    type(s6_t) function bsr01_f_s6(a, b, c) bind(c, name="bsr01_f_s6")
        integer(c_signed_char), value :: a, c
        integer(c_short), value :: b
        bsr01_f_s6%a = a
        bsr01_f_s6%b = b
        bsr01_f_s6%c = c
    end function

    type(sif_t) function bsr01_f_if(i, f) bind(c, name="bsr01_f_if")
        integer(c_int32_t), value :: i
        real(c_float), value :: f
        bsr01_f_if%i = i
        bsr01_f_if%f = f
    end function

    type(sf1_t) function bsr01_f_f1(a) bind(c, name="bsr01_f_f1")
        real(c_float), value :: a
        bsr01_f_f1%a = a
    end function

    type(sf3_t) function bsr01_f_f3(x, y, z) bind(c, name="bsr01_f_f3")
        real(c_float), value :: x, y, z
        bsr01_f_f3%x = x
        bsr01_f_f3%y = y
        bsr01_f_f3%z = z
    end function

    type(srect_t) function bsr01_f_rect(ox, oy, w, h) bind(c, name="bsr01_f_rect")
        real(c_float), value :: ox, oy, w, h
        bsr01_f_rect%o%x = ox
        bsr01_f_rect%o%y = oy
        bsr01_f_rect%w = w
        bsr01_f_rect%h = h
    end function

    type(sf5_t) function bsr01_f_f5(a, b, c, d, e) bind(c, name="bsr01_f_f5")
        real(c_float), value :: a, b, c, d, e
        bsr01_f_f5%a = a
        bsr01_f_f5%b = b
        bsr01_f_f5%c = c
        bsr01_f_f5%d = d
        bsr01_f_f5%e = e
    end function

    type(sd1_t) function bsr01_f_d1(a) bind(c, name="bsr01_f_d1")
        real(c_double), value :: a
        bsr01_f_d1%a = a
    end function

    type(sd2_t) function bsr01_f_d2(a, b) bind(c, name="bsr01_f_d2")
        real(c_double), value :: a, b
        bsr01_f_d2%a = a
        bsr01_f_d2%b = b
    end function

    type(sd3_t) function bsr01_f_d3(a, b, c) bind(c, name="bsr01_f_d3")
        real(c_double), value :: a, b, c
        bsr01_f_d3%v = [a, b, c]
    end function

    type(sd4_t) function bsr01_f_d4(a, b, c, d) bind(c, name="bsr01_f_d4")
        real(c_double), value :: a, b, c, d
        bsr01_f_d4%a = a
        bsr01_f_d4%b = b
        bsr01_f_d4%c = c
        bsr01_f_d4%d = d
    end function

    type(sd5_t) function bsr01_f_d5(a, b, c, d, e) bind(c, name="bsr01_f_d5")
        real(c_double), value :: a, b, c, d, e
        bsr01_f_d5%a = a
        bsr01_f_d5%b = b
        bsr01_f_d5%c = c
        bsr01_f_d5%d = d
        bsr01_f_d5%e = e
    end function

    type(si3_t) function bsr01_f_i3(a, b, c) bind(c, name="bsr01_f_i3")
        integer(c_int32_t), value :: a, b, c
        bsr01_f_i3%a = a
        bsr01_f_i3%b = b
        bsr01_f_i3%c = c
    end function

    type(sdi_t) function bsr01_f_di(a, b) bind(c, name="bsr01_f_di")
        real(c_double), value :: a
        integer(c_int32_t), value :: b
        bsr01_f_di%a = a
        bsr01_f_di%b = b
    end function

    type(sid_t) function bsr01_f_id(a, b) bind(c, name="bsr01_f_id")
        integer(c_int32_t), value :: a
        real(c_double), value :: b
        bsr01_f_id%a = a
        bsr01_f_id%b = b
    end function

    type(sfd_t) function bsr01_f_fd(a, b, c) bind(c, name="bsr01_f_fd")
        real(c_float), value :: a, b
        real(c_double), value :: c
        bsr01_f_fd%a = a
        bsr01_f_fd%b = b
        bsr01_f_fd%c = c
    end function

    type(sll2_t) function bsr01_f_ll2(a, b) bind(c, name="bsr01_f_ll2")
        integer(c_int64_t), value :: a, b
        bsr01_f_ll2%a = a
        bsr01_f_ll2%b = b
    end function

    type(sll3_t) function bsr01_f_ll3(a, b, c) bind(c, name="bsr01_f_ll3")
        integer(c_int64_t), value :: a, b, c
        bsr01_f_ll3%a = a
        bsr01_f_ll3%b = b
        bsr01_f_ll3%c = c
    end function

    type(sll3_t) function bsr01_f_sret_with_val(a, b, c, d, s) &
            bind(c, name="bsr01_f_sret_with_val")
        integer(c_int), value :: a, b, c, d
        type(sll2_t), value :: s
        bsr01_f_sret_with_val%a = int(a + b, c_int64_t) + s%a
        bsr01_f_sret_with_val%b = int(c + d, c_int64_t) + s%b
        bsr01_f_sret_with_val%c = s%a * s%b
    end function

    function bsr01_f_sret_with_cfi(n, arr) bind(c) result(r)
        integer(c_int), value :: n
        integer(c_int), intent(in) :: arr(:)
        type(sll3_t) :: r
        r%a = int(n, c_int64_t)
        r%b = int(size(arr), c_int64_t)
        r%c = int(sum(arr), c_int64_t)
    end function

    function bsr01_f_early_reg(flag) bind(c) result(r)
        integer(c_int), value :: flag
        type(si4_t) :: r
        if (flag == 0_c_int) then
            r%a = 111_c_int32_t
            return
        end if
        r%a = 222_c_int32_t
    end function

    function bsr01_f_early_sret(flag) bind(c) result(r)
        integer(c_int), value :: flag
        type(sll3_t) :: r
        if (flag == 0_c_int) then
            r%a = 1_c_int64_t
            r%b = 2_c_int64_t
            r%c = 3_c_int64_t
            return
        end if
        r%a = 4_c_int64_t
        r%b = 5_c_int64_t
        r%c = 6_c_int64_t
    end function

    function bsr01_f_counted_f2(x, y) bind(c) result(r)
        real(c_float), value :: x, y
        type(sf2_t) :: r
        bsr01_call_count = bsr01_call_count + 1_c_int
        r%x = x
        r%y = y
    end function

    function bsr01_f_counted_ll3(a, b, c) bind(c) result(r)
        integer(c_int64_t), value :: a, b, c
        type(sll3_t) :: r
        bsr01_call_count = bsr01_call_count + 1_c_int
        r%a = a
        r%b = b
        r%c = c
    end function

    subroutine call_alt_sret_iface()
        interface
            type(sll3_alt_t) function alt_ll3(a, b, c) bind(c, name="bsr01_c_ll3")
                import :: sll3_alt_t, c_int64_t
                integer(c_int64_t), value :: a, b, c
            end function
        end interface
        type(sll3_alt_t) :: alt
        alt = alt_ll3(17_c_int64_t, 18_c_int64_t, 19_c_int64_t)
        if (alt%x /= 17_c_int64_t .or. alt%y /= 18_c_int64_t .or. alt%z /= 19_c_int64_t) error stop 103
    end subroutine

    subroutine call_through_dummy(pfn, lfn)
        procedure(ptr_fn_t) :: pfn
        procedure(ll3_fn_t) :: lfn
        type(sptr_t) :: sp
        type(sll3_t) :: r
        sp = pfn(2_c_int, 1_c_int)
        if (.not. c_associated(sp%p, c_loc(bsr01_banana(2)))) error stop 101
        r = lfn(11_c_int64_t, 22_c_int64_t, 33_c_int64_t)
        if (r%a /= 11_c_int64_t .or. r%b /= 22_c_int64_t .or. r%c /= 33_c_int64_t) error stop 102
    end subroutine

end module

program bindc_struct_return_01
    use bindc_struct_return_01_mod
    implicit none

    type(sptr_t) :: sp
    type(si1_t) :: i1
    type(si2_t) :: i2
    type(s3_t) :: s3
    type(si4_t) :: i4
    type(s6_t) :: s6
    type(si8_t) :: i8
    type(sif_t) :: sif
    type(sf1_t) :: f1
    type(sf2_t) :: f2, f2b
    type(sf3_t) :: f3
    type(srect_t) :: rect
    type(sf5_t) :: f5
    type(sd1_t) :: d1
    type(sd2_t) :: d2
    type(sd3_t) :: d3
    type(sd4_t) :: d4
    type(sd5_t) :: d5
    type(si3_t) :: i3
    type(sdi_t) :: di
    type(sid_t) :: id
    type(sfd_t) :: fd
    type(sll2_t) :: ll2
    type(sll3_t) :: ll3
    procedure(ptr_fn_t), pointer :: pfp => null()
    procedure(ll3_fn_t), pointer :: lfp => null()
    type(fn_holder_t) :: holder
    type(c_funptr) :: cfp
    integer(c_int) :: cfi_arr(3)

    ! 1. Fortran calling C functions returning structs of every ABI class
    sp = bsr01_c_ptr(2_c_int, 1_c_int)
    if (.not. c_associated(sp%p, c_loc(bsr01_banana(2)))) error stop 1

    i1 = bsr01_c_i1(-7_c_signed_char)
    if (i1%a /= -7_c_signed_char) error stop 2

    i2 = bsr01_c_i2(-1234_c_short)
    if (i2%a /= -1234_c_short) error stop 3

    s3 = bsr01_c_s3(1_c_signed_char, -2_c_signed_char, 3_c_signed_char)
    if (s3%a /= 1 .or. s3%b /= -2 .or. s3%c /= 3) error stop 4

    i4 = bsr01_c_i4(42_c_int32_t)
    if (i4%a /= 42_c_int32_t) error stop 5

    s6 = bsr01_c_s6(5_c_signed_char, 1024_c_short, -9_c_signed_char)
    if (s6%a /= 5 .or. s6%b /= 1024 .or. s6%c /= -9) error stop 6

    i8 = bsr01_c_i8(9876543210_c_int64_t)
    if (i8%a /= 9876543210_c_int64_t) error stop 7

    sif = bsr01_c_if(11_c_int32_t, 2.5_c_float)
    if (sif%i /= 11 .or. sif%f /= 2.5_c_float) error stop 8

    f1 = bsr01_c_f1(3.25_c_float)
    if (f1%a /= 3.25_c_float) error stop 9

    f2 = bsr01_c_f2(3.0_c_float, 4.0_c_float)
    if (f2%x /= 3.0_c_float .or. f2%y /= 4.0_c_float) error stop 10

    f3 = bsr01_c_f3(1.0_c_float, 2.0_c_float, 3.0_c_float)
    if (f3%x /= 1.0_c_float .or. f3%y /= 2.0_c_float .or. f3%z /= 3.0_c_float) error stop 11

    rect = bsr01_c_rect(1.0_c_float, 2.0_c_float, 10.0_c_float, 5.0_c_float)
    if (rect%o%x /= 1.0_c_float .or. rect%o%y /= 2.0_c_float .or. &
        rect%w /= 10.0_c_float .or. rect%h /= 5.0_c_float) error stop 12

    f5 = bsr01_c_f5(1.0_c_float, 2.0_c_float, 3.0_c_float, 4.0_c_float, 5.0_c_float)
    if (f5%a /= 1.0_c_float .or. f5%b /= 2.0_c_float .or. f5%c /= 3.0_c_float .or. &
        f5%d /= 4.0_c_float .or. f5%e /= 5.0_c_float) error stop 13

    d1 = bsr01_c_d1(7.5_c_double)
    if (d1%a /= 7.5_c_double) error stop 14

    d2 = bsr01_c_d2(1.5_c_double, 2.5_c_double)
    if (d2%a /= 1.5_c_double .or. d2%b /= 2.5_c_double) error stop 15

    d3 = bsr01_c_d3(1.0_c_double, 2.0_c_double, 3.0_c_double)
    if (any(d3%v /= [1.0_c_double, 2.0_c_double, 3.0_c_double])) error stop 16

    d4 = bsr01_c_d4(1.0_c_double, 2.0_c_double, 3.0_c_double, 4.0_c_double)
    if (d4%a /= 1.0_c_double .or. d4%b /= 2.0_c_double .or. &
        d4%c /= 3.0_c_double .or. d4%d /= 4.0_c_double) error stop 17

    d5 = bsr01_c_d5(1.0_c_double, 2.0_c_double, 3.0_c_double, 4.0_c_double, 5.0_c_double)
    if (d5%a /= 1.0_c_double .or. d5%b /= 2.0_c_double .or. d5%c /= 3.0_c_double .or. &
        d5%d /= 4.0_c_double .or. d5%e /= 5.0_c_double) error stop 18

    i3 = bsr01_c_i3(10_c_int32_t, 20_c_int32_t, 30_c_int32_t)
    if (i3%a /= 10 .or. i3%b /= 20 .or. i3%c /= 30) error stop 19

    di = bsr01_c_di(4.5_c_double, 99_c_int32_t)
    if (di%a /= 4.5_c_double .or. di%b /= 99) error stop 20

    id = bsr01_c_id(88_c_int32_t, 6.25_c_double)
    if (id%a /= 88 .or. id%b /= 6.25_c_double) error stop 21

    fd = bsr01_c_fd(1.5_c_float, 2.5_c_float, 3.5_c_double)
    if (fd%a /= 1.5_c_float .or. fd%b /= 2.5_c_float .or. fd%c /= 3.5_c_double) error stop 22

    ll2 = bsr01_c_ll2(10000000000_c_int64_t, -20000000000_c_int64_t)
    if (ll2%a /= 10000000000_c_int64_t .or. ll2%b /= -20000000000_c_int64_t) error stop 23

    ll3 = bsr01_c_ll3(100_c_int64_t, 200_c_int64_t, 300_c_int64_t)
    if (ll3%a /= 100 .or. ll3%b /= 200 .or. ll3%c /= 300) error stop 24

    ! 2. Struct return used directly as argument and in ASSOCIATE
    f2b = bsr01_c_add_f2(f2, bsr01_c_f2(7.0_c_float, 6.0_c_float))
    if (f2b%x /= 10.0_c_float .or. f2b%y /= 10.0_c_float) error stop 25

    associate (ar => bsr01_c_ll3(7_c_int64_t, 8_c_int64_t, 9_c_int64_t))
        if (ar%a /= 7 .or. ar%b /= 8 .or. ar%c /= 9) error stop 26
    end associate

    ! 3. sret return combined with VALUE struct argument and 4 integer arguments
    ll3 = bsr01_c_sret_with_val(1_c_int, 2_c_int, 3_c_int, 4_c_int, &
        sll2_t(5_c_int64_t, 6_c_int64_t))
    if (ll3%a /= 8 .or. ll3%b /= 13 .or. ll3%c /= 30) error stop 27

    ! 4. C calling Fortran bind(c) functions returning structs
    if (bsr01_c_call_fortran() /= 0_c_int) error stop 28

    ! 5. Fortran calling Fortran bind(c) functions directly
    sp = bsr01_f_ptr(2_c_int, 1_c_int)
    if (.not. c_associated(sp%p, c_loc(bsr01_banana(2)))) error stop 29
    ll3 = bsr01_f_ll3(4_c_int64_t, 5_c_int64_t, 6_c_int64_t)
    if (ll3%a /= 4 .or. ll3%b /= 5 .or. ll3%c /= 6) error stop 30

    ! 6. Procedure pointers and dummy procedures (both C and Fortran targets)
    pfp => bsr01_c_ptr
    lfp => bsr01_c_ll3
    sp = pfp(2_c_int, 1_c_int)
    if (.not. c_associated(sp%p, c_loc(bsr01_banana(2)))) error stop 31
    ll3 = lfp(1_c_int64_t, 2_c_int64_t, 3_c_int64_t)
    if (ll3%a /= 1 .or. ll3%b /= 2 .or. ll3%c /= 3) error stop 32
    call call_through_dummy(bsr01_c_ptr, bsr01_c_ll3)
    call call_through_dummy(bsr01_f_ptr, bsr01_f_ll3)
    pfp => bsr01_f_ptr
    lfp => bsr01_f_ll3
    sp = pfp(2_c_int, 1_c_int)
    if (.not. c_associated(sp%p, c_loc(bsr01_banana(2)))) error stop 33
    ll3 = lfp(10_c_int64_t, 20_c_int64_t, 30_c_int64_t)
    if (ll3%a /= 10 .or. ll3%b /= 20 .or. ll3%c /= 30) error stop 34

    ! 7. Procedure-pointer components of a derived type
    holder%pfn => bsr01_c_ptr
    holder%lfn => bsr01_c_ll3
    sp = holder%pfn(2_c_int, 1_c_int)
    if (.not. c_associated(sp%p, c_loc(bsr01_banana(2)))) error stop 35
    ll3 = holder%lfn(41_c_int64_t, 42_c_int64_t, 43_c_int64_t)
    if (ll3%a /= 41 .or. ll3%b /= 42 .or. ll3%c /= 43) error stop 36

    ! 8. c_funloc / c_f_procpointer round-trip
    cfp = c_funloc(bsr01_f_ptr)
    call c_f_procpointer(cfp, pfp)
    sp = pfp(2_c_int, 1_c_int)
    if (.not. c_associated(sp%p, c_loc(bsr01_banana(2)))) error stop 37
    cfp = c_funloc(bsr01_f_ll3)
    call c_f_procpointer(cfp, lfp)
    ll3 = lfp(51_c_int64_t, 52_c_int64_t, 53_c_int64_t)
    if (ll3%a /= 51 .or. ll3%b /= 52 .or. ll3%c /= 53) error stop 38

    ! 9. sret combined with an assumed-shape (CFI descriptor) array argument
    cfi_arr = [10_c_int, 20_c_int, 30_c_int]
    ll3 = bsr01_f_sret_with_cfi(7_c_int, cfi_arr)
    if (ll3%a /= 7 .or. ll3%b /= 3 .or. ll3%c /= 60) error stop 39

    ! 10. Early return + RESULT(r) for both register and sret returns
    i4 = bsr01_f_early_reg(0_c_int)
    if (i4%a /= 111_c_int32_t) error stop 40
    i4 = bsr01_f_early_reg(1_c_int)
    if (i4%a /= 222_c_int32_t) error stop 41
    ll3 = bsr01_f_early_sret(0_c_int)
    if (ll3%a /= 1 .or. ll3%b /= 2 .or. ll3%c /= 3) error stop 42
    ll3 = bsr01_f_early_sret(1_c_int)
    if (ll3%a /= 4 .or. ll3%b /= 5 .or. ll3%c /= 6) error stop 43

    ! 11. Expression-position print evaluates bind(c) struct call once
    bsr01_call_count = 0_c_int
    print *, bsr01_f_counted_f2(1.5_c_float, 2.5_c_float)
    if (bsr01_call_count /= 1_c_int) error stop 44
    bsr01_call_count = 0_c_int
    print *, bsr01_f_counted_ll3(1_c_int64_t, 2_c_int64_t, 3_c_int64_t)
    if (bsr01_call_count /= 1_c_int) error stop 45

    ! 12. Distinct Fortran bind(c) struct type sharing the same C sret link name
    call call_alt_sret_iface()

    print *, "ok"
end program
