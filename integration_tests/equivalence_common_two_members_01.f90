! Local variables equivalenced with multiple members of the same COMMON block
! at offsets consistent with the block's storage sequence (F2023 8.10.3).
program equivalence_common_two_members_01
    implicit none
    call test_mre_2d_array()
    call test_reversed_order()
    call test_separate_statements_and_3way()
    call test_local_chain()
    call test_blank_common()
    call test_mixed_kinds()
    call test_forward_extension()
    call test_character_substrings()
    call test_sequence_derived_type()
    call test_nested_sequence_and_char()
    call test_aligned_complex()
    call test_after_pointer()
    call test_after_pointer_smaller_align()
    print *, "ok"
contains

    subroutine test_mre_2d_array()
        integer, parameter :: n = 3
        real :: xpt(0:n), ypt(0:n)
        common /eqctm1_ezdat/ xpt, ypt
        real :: prodat(0:n, 2)
        equivalence (prodat(0, 1), xpt), (prodat(0, 2), ypt)

        xpt = [1.0, 2.0, 3.0, 4.0]
        ypt = [5.0, 6.0, 7.0, 8.0]
        if (any(prodat(:, 1) /= [1.0, 2.0, 3.0, 4.0])) error stop 1
        if (any(prodat(:, 2) /= [5.0, 6.0, 7.0, 8.0])) error stop 2

        prodat(1, 1) = 11.0
        prodat(2, 2) = 22.0
        if (xpt(1) /= 11.0 .or. ypt(2) /= 22.0) error stop 3
    end subroutine

    subroutine test_reversed_order()
        real :: x2(-1:2), y2(-1:2)
        common /eqctm1_rev/ x2, y2
        real :: mat(-1:2, 2)
        equivalence (y2, mat(-1, 2)), (x2, mat(-1, 1))

        mat(:, 1) = [10.0, 20.0, 30.0, 40.0]
        mat(:, 2) = [50.0, 60.0, 70.0, 80.0]
        if (any(x2 /= [10.0, 20.0, 30.0, 40.0])) error stop 4
        if (any(y2 /= [50.0, 60.0, 70.0, 80.0])) error stop 5
    end subroutine

    subroutine test_separate_statements_and_3way()
        real :: a, b, c
        common /eqctm1_three/ a, b, c
        real :: v(3), w(2)
        equivalence (a, v(1))
        equivalence (v(3), c, w(1))

        a = 1.5
        b = 2.5
        c = 3.5
        if (v(1) /= 1.5 .or. v(2) /= 2.5 .or. v(3) /= 3.5) error stop 6
        if (w(1) /= 3.5) error stop 7
        w(1) = 9.5
        if (c /= 9.5 .or. v(3) /= 9.5) error stop 8
    end subroutine

    subroutine test_local_chain()
        real :: a, b, c
        common /eqctm1_chain/ a, b, c
        real :: p(3), q(2)
        equivalence (p(2), q(1))
        equivalence (p(1), a), (q(2), c)

        a = 10.0
        b = 20.0
        c = 30.0
        if (p(1) /= 10.0 .or. p(2) /= 20.0 .or. p(3) /= 30.0) error stop 9
        if (q(1) /= 20.0 .or. q(2) /= 30.0) error stop 10
        q(1) = 99.0
        if (b /= 99.0 .or. p(2) /= 99.0) error stop 11
    end subroutine

    subroutine test_blank_common()
        integer :: u(2), v(2), uv(4)
        common u, v
        equivalence (uv(1), u(1)), (uv(3), v(1))

        u = [1, 2]
        v = [3, 4]
        if (any(uv /= [1, 2, 3, 4])) error stop 12
        uv(4) = 44
        if (v(2) /= 44) error stop 13
    end subroutine

    subroutine test_mixed_kinds()
        integer(8) :: d1, d2
        common /eqctm1_mixed/ d1, d2
        integer(4) :: iarr(4)
        equivalence (iarr(1), d1), (iarr(3), d2)

        d1 = 0_8
        d2 = 0_8
        iarr = [1, 0, 2, 0]
        if (d1 == 0_8 .or. d2 == 0_8) error stop 14
        d1 = 42_8
        d2 = 99_8
        if (iarr(1) == 0 .and. iarr(2) == 0) error stop 15
        if (iarr(3) == 0 .and. iarr(4) == 0) error stop 16
    end subroutine

    subroutine test_forward_extension()
        integer :: e1(2), e2(2)
        common /eqctm1_ext/ e1, e2
        integer :: f1(6), f2(4)
        equivalence (e1(1), f1(1)), (e2(1), f2(1)), (f1(5), f2(3))

        f1 = [1, 2, 3, 4, 5, 6]
        if (any(e1 /= [1, 2]) .or. any(e2 /= [3, 4])) error stop 17
        if (any(f2 /= [3, 4, 5, 6])) error stop 18
        f2(4) = 60
        if (f1(6) /= 60) error stop 19
    end subroutine

    subroutine test_character_substrings()
        character(len=4) :: s1, s2
        common /eqctm1_char/ s1, s2
        character(len=8) :: big
        equivalence (big(1:4), s1), (big(5:8), s2)

        s1 = "abcd"
        s2 = "efgh"
        if (big /= "abcdefgh") error stop 20
        big(3:6) = "WXYZ"
        if (s1 /= "abWX" .or. s2 /= "YZgh") error stop 21
    end subroutine

    subroutine test_sequence_derived_type()
        type :: pair_t
            sequence
            integer :: u, v
        end type
        type(pair_t) :: p1, p2, parr(2)
        common /eqctm1_seq/ p1, p2
        equivalence (parr(1), p1), (parr(2), p2)

        p1 = pair_t(1, 2)
        p2 = pair_t(3, 4)
        if (parr(1)%u /= 1 .or. parr(1)%v /= 2) error stop 22
        if (parr(2)%u /= 3 .or. parr(2)%v /= 4) error stop 23
        parr(2)%v = 40
        if (p2%v /= 40) error stop 24
    end subroutine

    subroutine test_nested_sequence_and_char()
        type :: inner_t
            sequence
            integer(4) :: k
            character(len=4) :: tag
        end type
        type :: outer_t
            sequence
            type(inner_t) :: item
            integer(4) :: vals(2)
        end type
        type(outer_t) :: o1, o2, oarr(2)
        common /eqctm1_nested/ o1, o2
        equivalence (oarr(1), o1), (oarr(2), o2)

        o1%item%k = 7
        o1%item%tag = "abcd"
        o1%vals = [10, 20]
        o2%item%k = 9
        o2%item%tag = "wxyz"
        o2%vals = [30, 40]
        if (oarr(1)%item%k /= 7 .or. oarr(1)%item%tag /= "abcd") error stop 25
        if (any(oarr(1)%vals /= [10, 20])) error stop 26
        if (oarr(2)%item%k /= 9 .or. oarr(2)%item%tag /= "wxyz") error stop 27
        if (any(oarr(2)%vals /= [30, 40])) error stop 28
        oarr(2)%vals(2) = 99
        if (o2%vals(2) /= 99) error stop 29
    end subroutine

    subroutine test_aligned_complex()
        real(8) :: a8
        complex(8) :: z8
        common /eqctm1_c8/ a8, z8
        real(8) :: arr8(3)
        equivalence (a8, arr8(1)), (z8, arr8(2))

        real(4) :: a4
        complex(4) :: z4
        common /eqctm1_c4/ a4, z4
        real(4) :: arr4(3)
        equivalence (a4, arr4(1)), (z4, arr4(2))

        arr8 = 0.0d0
        a8 = 1.5d0
        z8 = (2.5d0, 3.5d0)
        if (arr8(1) /= 1.5d0 .or. arr8(2) /= 2.5d0 .or. arr8(3) /= 3.5d0) error stop 30
        arr8(3) = 7.5d0
        if (aimag(z8) /= 7.5d0) error stop 31

        arr4 = 0.0
        a4 = 4.0
        z4 = (5.0, 6.0)
        if (arr4(1) /= 4.0 .or. arr4(2) /= 5.0 .or. arr4(3) /= 6.0) error stop 32
        arr4(2) = 8.0
        if (real(z4) /= 8.0) error stop 33
    end subroutine

    subroutine test_after_pointer()
        real, target :: tgt
        real, pointer :: ptr
        real :: x(2), y(2), xy(4)
        common /eqctm1_ptr/ ptr, x, y
        equivalence (xy(1), x(1)), (xy(3), y(1))

        tgt = 123.0
        ptr => tgt
        x = [1.0, 2.0]
        y = [3.0, 4.0]
        if (any(xy /= [1.0, 2.0, 3.0, 4.0])) error stop 34
        xy(4) = 44.0
        if (y(2) /= 44.0) error stop 35
        if (ptr /= 123.0) error stop 36
    end subroutine

    subroutine test_after_pointer_smaller_align()
        real, target :: tgt
        real, pointer :: ptr
        integer(4) :: a
        integer(1) :: b(4), raw(8)
        common /eqctm1_ptr_mix/ ptr, a, b
        equivalence (raw(1), a), (raw(5), b(1))

        tgt = 5.0
        ptr => tgt
        a = 0
        b = [10_1, 20_1, 30_1, 40_1]
        if (any(raw(5:8) /= [10_1, 20_1, 30_1, 40_1])) error stop 37
        raw(6) = 99_1
        if (b(2) /= 99_1) error stop 38
        a = 1
        if (all(raw(1:4) == 0_1)) error stop 39
        if (ptr /= 5.0) error stop 40
    end subroutine

end program
