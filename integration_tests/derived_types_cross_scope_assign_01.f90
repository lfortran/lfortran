module derived_types_cross_scope_assign_01_seq_mod
    implicit none
    type :: seq_pair_t
        sequence
        integer :: a
        real :: b
    end type seq_pair_t
    type(seq_pair_t) :: mod_seq
    type(seq_pair_t) :: mod_seq_arr(2)
end module derived_types_cross_scope_assign_01_seq_mod

module derived_types_cross_scope_assign_01_bindc_mod
    use iso_c_binding, only: c_int, c_double
    implicit none
    type, bind(c) :: bindc_pair_t
        integer(c_int) :: x
        real(c_double) :: y
    end type bindc_pair_t
    type(bindc_pair_t) :: mod_bindc
    type(bindc_pair_t) :: mod_bindc_arr(2)
end module derived_types_cross_scope_assign_01_bindc_mod

program derived_types_cross_scope_assign_01
    use derived_types_cross_scope_assign_01_seq_mod, only: mod_seq, mod_seq_arr
    use derived_types_cross_scope_assign_01_bindc_mod, only: mod_bindc, mod_bindc_arr
    use iso_c_binding, only: c_int, c_double
    implicit none

    type :: seq_pair_t
        sequence
        integer :: a
        real :: b
    end type seq_pair_t

    type, bind(c) :: bindc_pair_t
        integer(c_int) :: x
        real(c_double) :: y
    end type bindc_pair_t

    type(seq_pair_t) :: s1, s2, sa1(2), sa2(2)
    type(bindc_pair_t) :: c1, c2, ca1(2), ca2(2)

    s1%a = 42
    s1%b = 3.5
    mod_seq = s1
    s2 = mod_seq
    if (s2%a /= 42 .or. abs(s2%b - 3.5) > 1.0e-6) error stop 1

    sa1(1) = seq_pair_t(1, 1.5)
    sa1(2) = seq_pair_t(2, 2.5)
    mod_seq_arr = sa1
    sa2 = mod_seq_arr
    if (sa2(1)%a /= 1 .or. sa2(2)%a /= 2) error stop 2
    if (abs(sa2(1)%b - 1.5) > 1.0e-6 .or. abs(sa2(2)%b - 2.5) > 1.0e-6) error stop 3

    c1%x = 7_c_int
    c1%y = 2.25_c_double
    mod_bindc = c1
    c2 = mod_bindc
    if (c2%x /= 7_c_int .or. abs(c2%y - 2.25_c_double) > 1.0e-12_c_double) error stop 4

    ca1(1) = bindc_pair_t(10_c_int, 4.5_c_double)
    ca1(2) = bindc_pair_t(20_c_int, 5.5_c_double)
    mod_bindc_arr = ca1
    ca2 = mod_bindc_arr
    if (ca2(1)%x /= 10_c_int .or. ca2(2)%x /= 20_c_int) error stop 5
    if (abs(ca2(1)%y - 4.5_c_double) > 1.0e-12_c_double .or. &
        abs(ca2(2)%y - 5.5_c_double) > 1.0e-12_c_double) error stop 6

    print *, "ok"
end program derived_types_cross_scope_assign_01
