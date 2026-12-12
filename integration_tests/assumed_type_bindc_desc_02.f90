! A bind(c) Fortran procedure with a type(*), dimension(..) dummy receives a
! C descriptor whose base_addr is the raw data address (and byte strides in
! terms of runtime elem_len), not an ~assumed_type wrapper (#17175).
module assumed_type_bindc_desc_02_mod
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr, c_size_t, &
        c_intptr_t, c_loc, c_f_pointer, c_associated, c_sizeof
    implicit none

    interface
        integer(c_int) function c_probe(d, expected, elem_len, rnk, ext, sm, out_sum) &
                bind(c, name='assumed_type_bindc_desc_02_probe')
            import :: c_int, c_double, c_ptr, c_size_t, c_intptr_t
            type(*), dimension(..), intent(in) :: d
            type(c_ptr), value :: expected
            integer(c_size_t), value :: elem_len
            integer(c_int), value :: rnk
            integer(c_intptr_t), intent(in) :: ext(*), sm(*)
            real(c_double), intent(out) :: out_sum
        end function

        integer(c_int) function from_c() bind(c, name='assumed_type_bindc_desc_02_from_c')
            import :: c_int
        end function
    end interface

contains

    ! Non-bind(c) Fortran callee receiving a forwarded type(*), dimension(..)
    subroutine check_non_bindc(y, expected, exp_rank, exp_size, exp_contig, exp_first)
        type(*), dimension(..), target, intent(in) :: y
        type(c_ptr), intent(in) :: expected
        integer(c_int), intent(in) :: exp_rank, exp_size, exp_first
        logical, intent(in) :: exp_contig
        integer(c_int), pointer :: p

        if (rank(y) /= exp_rank) error stop 201
        if (exp_rank > 0) then
            if (size(y) /= exp_size) error stop 202
        end if
        if (is_contiguous(y) .neqv. exp_contig) error stop 203
        if (exp_contig) then
            if (.not. c_associated(c_loc(y), expected)) error stop 204
            if (exp_first /= 0) then
                call c_f_pointer(c_loc(y), p)
                if (p /= exp_first) error stop 205
            end if
        end if
    end subroutine

    ! bind(c) Fortran callee checking rank, size, is_contiguous, c_loc, and
    ! forwarding to a non-bind(c) Fortran procedure.
    integer(c_int) function check_bindc(x, expected, exp_rank, exp_size, &
            exp_contig, exp_first) bind(c, name='assumed_type_bindc_desc_02_check_c')
        type(*), dimension(..), target, intent(in) :: x
        type(c_ptr), value :: expected
        integer(c_int), value :: exp_rank, exp_size, exp_contig, exp_first
        integer(c_int), pointer :: p
        logical :: want_contig

        check_bindc = 0
        want_contig = (exp_contig /= 0)
        if (rank(x) /= exp_rank) then
            check_bindc = -1
            return
        end if
        if (exp_rank > 0) then
            if (size(x) /= exp_size) then
                check_bindc = -2
                return
            end if
        end if
        if (is_contiguous(x) .neqv. want_contig) then
            check_bindc = -3
            return
        end if
        if (want_contig) then
            if (.not. c_associated(c_loc(x), expected)) then
                check_bindc = -4
                return
            end if
            if (exp_first /= 0) then
                call c_f_pointer(c_loc(x), p)
                if (p /= exp_first) then
                    check_bindc = -5
                    return
                end if
            end if
        end if
        call check_non_bindc(x, expected, exp_rank, exp_size, want_contig, exp_first)
        check_bindc = 1
    end function

    ! bind(c) Fortran wrapper forwarding x to a bind(c) C routine (MPI pattern)
    integer(c_int) function fwd_bindc(x, expected, elem_len, rnk, ext, sm, out_sum) &
            bind(c, name='assumed_type_bindc_desc_02_fwd_c')
        type(*), dimension(..), intent(in) :: x
        type(c_ptr), value :: expected
        integer(c_size_t), value :: elem_len
        integer(c_int), value :: rnk
        integer(c_intptr_t), intent(in) :: ext(*), sm(*)
        real(c_double), intent(out) :: out_sum

        fwd_bindc = c_probe(x, expected, elem_len, rnk, ext, sm, out_sum)
    end function

    ! bind(c) Fortran callee with an optional type(*), dimension(..) dummy
    integer(c_int) function opt_bindc(x, expected) &
            bind(c, name='assumed_type_bindc_desc_02_opt_c')
        type(*), dimension(..), target, optional, intent(in) :: x
        type(c_ptr), value :: expected

        if (.not. present(x)) then
            opt_bindc = 0
            return
        end if
        if (rank(x) /= 1 .or. size(x) /= 12) then
            opt_bindc = -1
            return
        end if
        if (.not. is_contiguous(x)) then
            opt_bindc = -2
            return
        end if
        if (.not. c_associated(c_loc(x), expected)) then
            opt_bindc = -3
            return
        end if
        opt_bindc = 1
    end function

end module assumed_type_bindc_desc_02_mod

program assumed_type_bindc_desc_02
    use assumed_type_bindc_desc_02_mod
    implicit none

    integer(c_int), target :: s
    integer(c_int), target :: a(4), v(12), m(3, 4)
    real(c_double), target :: dv(3)
    integer(c_int) :: i, rc
    integer(c_size_t) :: si, sd
    integer(c_intptr_t) :: ext1(1), sm1(1), ext2(2), sm2(2)
    real(c_double) :: total

    si = c_sizeof(s)
    sd = c_sizeof(dv(1))
    s = 42
    a = [10_c_int, 20_c_int, 30_c_int, 40_c_int]
    v = [(i, i = 1, 12)]
    m = reshape(v, [3, 4])
    dv = [1.5_c_double, 2.5_c_double, 3.5_c_double]

    ! 1. Fortran -> bind(c) Fortran (c_loc, rank, size, is_contiguous, non-bind(c) fwd)
    if (check_bindc(s, c_loc(s), 0_c_int, 1_c_int, 1_c_int, 42_c_int) /= 1) error stop 1
    if (check_bindc(a, c_loc(a), 1_c_int, 4_c_int, 1_c_int, 10_c_int) /= 1) error stop 2
    if (check_bindc(v(2:11:3), c_loc(v(2)), 1_c_int, 4_c_int, 0_c_int, 0_c_int) /= 1) error stop 3
    if (check_bindc(m, c_loc(m), 2_c_int, 12_c_int, 1_c_int, 1_c_int) /= 1) error stop 4
    if (check_bindc(m(2:3, 1:4:2), c_loc(m(2, 1)), 2_c_int, 4_c_int, 0_c_int, 0_c_int) /= 1) error stop 5
    if (check_bindc(dv, c_loc(dv), 1_c_int, 3_c_int, 1_c_int, 0_c_int) /= 1) error stop 6

    ! 2. Fortran -> bind(c) Fortran -> bind(c) C
    ext1 = [0_c_intptr_t]
    sm1 = [0_c_intptr_t]
    rc = fwd_bindc(s, c_loc(s), si, 0_c_int, ext1, sm1, total)
    if (rc /= 1 .or. abs(total - 42.0_c_double) > 1.0e-12_c_double) error stop 11

    ext1 = [4_c_intptr_t]
    sm1 = [int(si, c_intptr_t)]
    rc = fwd_bindc(a, c_loc(a), si, 1_c_int, ext1, sm1, total)
    if (rc /= 1 .or. abs(total - 100.0_c_double) > 1.0e-12_c_double) error stop 12

    ext1 = [4_c_intptr_t]
    sm1 = [3_c_intptr_t * int(si, c_intptr_t)]
    rc = fwd_bindc(v(2:11:3), c_loc(v(2)), si, 1_c_int, ext1, sm1, total)
    if (rc /= 1 .or. abs(total - 26.0_c_double) > 1.0e-12_c_double) error stop 13

    ext2 = [3_c_intptr_t, 4_c_intptr_t]
    sm2 = [int(si, c_intptr_t), 3_c_intptr_t * int(si, c_intptr_t)]
    rc = fwd_bindc(m, c_loc(m), si, 2_c_int, ext2, sm2, total)
    if (rc /= 1 .or. abs(total - 78.0_c_double) > 1.0e-12_c_double) error stop 14

    ext2 = [2_c_intptr_t, 2_c_intptr_t]
    sm2 = [int(si, c_intptr_t), 6_c_intptr_t * int(si, c_intptr_t)]
    rc = fwd_bindc(m(2:3, 1:4:2), c_loc(m(2, 1)), si, 2_c_int, ext2, sm2, total)
    if (rc /= 1 .or. abs(total - 22.0_c_double) > 1.0e-12_c_double) error stop 15

    ext1 = [3_c_intptr_t]
    sm1 = [int(sd, c_intptr_t)]
    rc = fwd_bindc(dv, c_loc(dv), sd, 1_c_int, ext1, sm1, total)
    if (rc /= 1 .or. abs(total - 7.5_c_double) > 1.0e-12_c_double) error stop 16

    ! 3. Optional dummy from Fortran (absent and present)
    if (opt_bindc(expected=c_loc(v)) /= 0) error stop 21
    if (opt_bindc(v, c_loc(v)) /= 1) error stop 22

    ! 4. C CFI_establish / CFI_section -> bind(c) Fortran -> bind(c) C
    if (from_c() /= 1) error stop 31

    print *, "ok"
end program assumed_type_bindc_desc_02
