! Forwarding an assumed-rank dummy (typed or type(*), from either a
! non-bind(c) or bind(c) Fortran procedure) to a bind(c) C procedure with
! a dimension(..) dummy must preserve elem_len, rank, base_addr, and every
! dim[] extent and byte stride (#17174).
module assumed_type_bindc_desc_03_mod
    use, intrinsic :: iso_c_binding, only: c_int, c_ptr, c_size_t, &
        c_intptr_t, c_loc, c_sizeof
    implicit none

    interface
        integer(c_int) function probe_typed(d, expected, elem_len, rnk, ext, &
                sm, exp_first, exp_sum) bind(c, name='assumed_type_bindc_desc_03_probe')
            import :: c_int, c_ptr, c_size_t, c_intptr_t
            integer(c_int), dimension(..), intent(in) :: d
            type(c_ptr), value :: expected
            integer(c_size_t), value :: elem_len
            integer(c_int), value :: rnk, exp_first, exp_sum
            integer(c_intptr_t), intent(in) :: ext(*), sm(*)
        end function

        integer(c_int) function probe_ts(d, expected, elem_len, rnk, ext, &
                sm, exp_first, exp_sum) bind(c, name='assumed_type_bindc_desc_03_probe')
            import :: c_int, c_ptr, c_size_t, c_intptr_t
            type(*), dimension(..), intent(in) :: d
            type(c_ptr), value :: expected
            integer(c_size_t), value :: elem_len
            integer(c_int), value :: rnk, exp_first, exp_sum
            integer(c_intptr_t), intent(in) :: ext(*), sm(*)
        end function
    end interface

contains

    integer(c_int) function fwd_typed(x, expected, elem_len, rnk, ext, sm, &
            exp_first, exp_sum)
        integer(c_int), dimension(..), intent(in) :: x
        type(c_ptr), intent(in) :: expected
        integer(c_size_t), intent(in) :: elem_len
        integer(c_int), intent(in) :: rnk, exp_first, exp_sum
        integer(c_intptr_t), intent(in) :: ext(*), sm(*)
        fwd_typed = probe_typed(x, expected, elem_len, rnk, ext, sm, &
            exp_first, exp_sum)
    end function

    integer(c_int) function fwd_typed_bindc(x, expected, elem_len, rnk, ext, &
            sm, exp_first, exp_sum) bind(c, name='assumed_type_bindc_desc_03_fwd_typed')
        integer(c_int), dimension(..), intent(in) :: x
        type(c_ptr), value :: expected
        integer(c_size_t), value :: elem_len
        integer(c_int), value :: rnk, exp_first, exp_sum
        integer(c_intptr_t), intent(in) :: ext(*), sm(*)
        fwd_typed_bindc = probe_typed(x, expected, elem_len, rnk, ext, sm, &
            exp_first, exp_sum)
    end function

    integer(c_int) function fwd_ts(x, expected, elem_len, rnk, ext, sm, &
            exp_first, exp_sum)
        type(*), dimension(..), intent(in) :: x
        type(c_ptr), intent(in) :: expected
        integer(c_size_t), intent(in) :: elem_len
        integer(c_int), intent(in) :: rnk, exp_first, exp_sum
        integer(c_intptr_t), intent(in) :: ext(*), sm(*)
        fwd_ts = probe_ts(x, expected, elem_len, rnk, ext, sm, &
            exp_first, exp_sum)
    end function

    integer(c_int) function fwd_ts_bindc(x, expected, elem_len, rnk, ext, sm, &
            exp_first, exp_sum) bind(c, name='assumed_type_bindc_desc_03_fwd_ts')
        type(*), dimension(..), intent(in) :: x
        type(c_ptr), value :: expected
        integer(c_size_t), value :: elem_len
        integer(c_int), value :: rnk, exp_first, exp_sum
        integer(c_intptr_t), intent(in) :: ext(*), sm(*)
        fwd_ts_bindc = probe_ts(x, expected, elem_len, rnk, ext, sm, &
            exp_first, exp_sum)
    end function

end module assumed_type_bindc_desc_03_mod

program assumed_type_bindc_desc_03
    use assumed_type_bindc_desc_03_mod
    implicit none

    integer(c_int), target :: s, a(4), b(2, 3)
    integer(c_size_t) :: si
    integer(c_intptr_t) :: ext1(1), sm1(1), ext2(2), sm2(2)

    si = c_sizeof(s)
    s = 99_c_int
    a = [10_c_int, 20_c_int, 30_c_int, 40_c_int]
    b = reshape([1_c_int, 2_c_int, 3_c_int, 4_c_int, 5_c_int, 6_c_int], [2, 3])

    ! Rank-0 scalar across all four forwarding forms
    ext1 = [0_c_intptr_t]
    sm1 = [0_c_intptr_t]
    if (probe_typed(s, c_loc(s), si, 0_c_int, ext1, sm1, 99_c_int, 99_c_int) /= 1) error stop 1
    if (fwd_typed(s, c_loc(s), si, 0_c_int, ext1, sm1, 99_c_int, 99_c_int) /= 1) error stop 2
    if (fwd_typed_bindc(s, c_loc(s), si, 0_c_int, ext1, sm1, 99_c_int, 99_c_int) /= 1) error stop 3
    if (fwd_ts(s, c_loc(s), si, 0_c_int, ext1, sm1, 99_c_int, 99_c_int) /= 1) error stop 4
    if (fwd_ts_bindc(s, c_loc(s), si, 0_c_int, ext1, sm1, 99_c_int, 99_c_int) /= 1) error stop 5

    ! Rank-1 contiguous array
    ext1 = [4_c_intptr_t]
    sm1 = [int(si, c_intptr_t)]
    if (probe_typed(a, c_loc(a), si, 1_c_int, ext1, sm1, 10_c_int, 100_c_int) /= 1) error stop 11
    if (fwd_typed(a, c_loc(a), si, 1_c_int, ext1, sm1, 10_c_int, 100_c_int) /= 1) error stop 12
    if (fwd_typed_bindc(a, c_loc(a), si, 1_c_int, ext1, sm1, 10_c_int, 100_c_int) /= 1) error stop 13
    if (fwd_ts(a, c_loc(a), si, 1_c_int, ext1, sm1, 10_c_int, 100_c_int) /= 1) error stop 14
    if (fwd_ts_bindc(a, c_loc(a), si, 1_c_int, ext1, sm1, 10_c_int, 100_c_int) /= 1) error stop 15

    ! Rank-1 non-contiguous strided section a(1:4:2) = [10, 30]
    ext1 = [2_c_intptr_t]
    sm1 = [2_c_intptr_t * int(si, c_intptr_t)]
    if (fwd_typed(a(1:4:2), c_loc(a(1)), si, 1_c_int, ext1, sm1, 10_c_int, 40_c_int) /= 1) error stop 21
    if (fwd_typed_bindc(a(1:4:2), c_loc(a(1)), si, 1_c_int, ext1, sm1, 10_c_int, 40_c_int) /= 1) error stop 22
    if (fwd_ts(a(1:4:2), c_loc(a(1)), si, 1_c_int, ext1, sm1, 10_c_int, 40_c_int) /= 1) error stop 23
    if (fwd_ts_bindc(a(1:4:2), c_loc(a(1)), si, 1_c_int, ext1, sm1, 10_c_int, 40_c_int) /= 1) error stop 24

    ! Rank-2 contiguous array b(2, 3)
    ext2 = [2_c_intptr_t, 3_c_intptr_t]
    sm2 = [int(si, c_intptr_t), 2_c_intptr_t * int(si, c_intptr_t)]
    if (probe_typed(b, c_loc(b), si, 2_c_int, ext2, sm2, 1_c_int, 21_c_int) /= 1) error stop 31
    if (fwd_typed(b, c_loc(b), si, 2_c_int, ext2, sm2, 1_c_int, 21_c_int) /= 1) error stop 32
    if (fwd_typed_bindc(b, c_loc(b), si, 2_c_int, ext2, sm2, 1_c_int, 21_c_int) /= 1) error stop 33
    if (fwd_ts(b, c_loc(b), si, 2_c_int, ext2, sm2, 1_c_int, 21_c_int) /= 1) error stop 34
    if (fwd_ts_bindc(b, c_loc(b), si, 2_c_int, ext2, sm2, 1_c_int, 21_c_int) /= 1) error stop 35

    ! Rank-2 non-contiguous section b(:, 1:3:2) -> [1, 2, 5, 6]
    ext2 = [2_c_intptr_t, 2_c_intptr_t]
    sm2 = [int(si, c_intptr_t), 4_c_intptr_t * int(si, c_intptr_t)]
    if (fwd_typed(b(:, 1:3:2), c_loc(b(1, 1)), si, 2_c_int, ext2, sm2, 1_c_int, 14_c_int) /= 1) error stop 41
    if (fwd_typed_bindc(b(:, 1:3:2), c_loc(b(1, 1)), si, 2_c_int, ext2, sm2, 1_c_int, 14_c_int) /= 1) error stop 42
    if (fwd_ts(b(:, 1:3:2), c_loc(b(1, 1)), si, 2_c_int, ext2, sm2, 1_c_int, 14_c_int) /= 1) error stop 43
    if (fwd_ts_bindc(b(:, 1:3:2), c_loc(b(1, 1)), si, 2_c_int, ext2, sm2, 1_c_int, 14_c_int) /= 1) error stop 44

    print *, "ok"
end program assumed_type_bindc_desc_03
