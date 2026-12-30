module value_array_dummy_01_mod
    implicit none
    type :: box_t
        integer :: id
        integer, allocatable :: vals(:)
    end type box_t
contains
    subroutine mut_assumed_1d(v)
        integer, value :: v(:)
        integer :: w(size(v))
        w = v
        v = v + 1
        if (size(v) > 0) then
            if (any(v /= w + 1)) error stop 1
        end if
    end subroutine mut_assumed_1d

    subroutine mut_explicit_fixed(v)
        integer, value :: v(3)
        v = v + 10
        if (any(v /= [11, 12, 13])) error stop 2
    end subroutine mut_explicit_fixed

    subroutine mut_explicit_runtime(v, n)
        integer, intent(in) :: n
        integer, value :: v(n)
        v = v + 100
        if (n == 3 .and. any(v /= [101, 102, 103])) error stop 3
    end subroutine mut_explicit_runtime

    subroutine mut_assumed_2d(v)
        integer, value :: v(:,:)
        v = v * 2
        if (v(1, 1) /= 2 .or. v(2, 1) /= 4 .or. v(1, 2) /= 6 .or. v(2, 2) /= 8) error stop 4
    end subroutine mut_assumed_2d

    subroutine mut_real(v)
        real, value :: v(:)
        v = v + 1.5
        if (abs(v(1) - 2.5) > 1e-6 .or. abs(v(3) - 4.5) > 1e-6) error stop 5
    end subroutine mut_real

    subroutine mut_char_assumed(v)
        character(*), value :: v(:)
        if (len(v) /= 4) error stop 6
        v(1) = "ZZZZ"
        if (v(1) /= "ZZZZ" .or. v(2) /= "bbbb") error stop 7
    end subroutine mut_char_assumed

    subroutine mut_char_fixed(v)
        character(len=4), value :: v(2)
        v(1) = "YYYY"
        if (v(1) /= "YYYY" .or. v(2) /= "bbbb") error stop 8
    end subroutine mut_char_fixed

    subroutine mut_char_explicit_assumed_len(v)
        character(*), value :: v(2)
        if (len(v) /= 4) error stop 9
        v(2) = "XXXX"
        if (v(1) /= "aaaa" .or. v(2) /= "XXXX") error stop 10
    end subroutine mut_char_explicit_assumed_len

    subroutine mut_derived_assumed(v)
        type(box_t), value :: v(:)
        v(1)%id = 99
        v(1)%vals(1) = 999
        if (v(1)%id /= 99 .or. v(1)%vals(1) /= 999) error stop 11
    end subroutine mut_derived_assumed

    subroutine mut_derived_explicit(v)
        type(box_t), value :: v(2)
        v(2)%id = 88
        v(2)%vals(2) = 888
        if (v(2)%id /= 88 .or. v(2)%vals(2) /= 888) error stop 12
    end subroutine mut_derived_explicit

    subroutine mut_custom_lbound(v)
        integer, value :: v(2:)
        if (lbound(v, 1) /= 2 .or. ubound(v, 1) /= 4) error stop 13
        v(2) = 77
        if (v(2) /= 77 .or. v(3) /= 2 .or. v(4) /= 3) error stop 14
    end subroutine mut_custom_lbound

    subroutine mut_optional(v, was_present)
        integer, value, optional :: v(:)
        logical, intent(out) :: was_present
        was_present = present(v)
        if (present(v)) then
            v = v + 5
            if (any(v /= [6, 7, 8])) error stop 15
        end if
    end subroutine mut_optional

    subroutine check_alias(x, y)
        integer, intent(in), value :: x(:)
        integer, intent(inout) :: y(:)
        y = y * 10
        if (any(x /= [1, 2, 3])) error stop 16
        if (any(y /= [10, 20, 30])) error stop 17
    end subroutine check_alias

    subroutine helper_inout_assumed(w)
        integer, intent(inout) :: w(:)
        w = w + 7
    end subroutine helper_inout_assumed

    subroutine helper_inout_explicit(w)
        integer, intent(inout) :: w(3)
        w = w + 7
    end subroutine helper_inout_explicit

    subroutine mut_via_helper_and_nested(v1, v2)
        integer, value :: v1(:)
        integer, value :: v2(3)
        call helper_inout_assumed(v1)
        call helper_inout_explicit(v2)
        call inner()
        if (any(v1 /= [9, 10, 11])) error stop 18
        if (any(v2 /= [9, 10, 11])) error stop 19
    contains
        subroutine inner()
            v1 = v1 + 1
            v2 = v2 + 1
        end subroutine inner
    end subroutine mut_via_helper_and_nested
end module value_array_dummy_01_mod

program value_array_dummy_01
    use value_array_dummy_01_mod
    implicit none
    integer :: a(3), a5(5), m2(2, 2)
    real :: r(3)
    character(len=4) :: c(2)
    type(box_t) :: b(2)
    logical :: was_present

    ! 1. Assumed-shape 1D integer
    a = [1, 2, 3]
    call mut_assumed_1d(a)
    if (any(a /= [1, 2, 3])) error stop 20

    ! 2. Explicit-shape fixed 1D integer
    a = [1, 2, 3]
    call mut_explicit_fixed(a)
    if (any(a /= [1, 2, 3])) error stop 21

    ! 3. Explicit-shape runtime 1D integer
    a = [1, 2, 3]
    call mut_explicit_runtime(a, 3)
    if (any(a /= [1, 2, 3])) error stop 22

    ! 4. Non-contiguous slice
    a5 = [10, 20, 30, 40, 50]
    call mut_assumed_1d(a5(1:5:2))
    if (any(a5 /= [10, 20, 30, 40, 50])) error stop 23

    ! 5. Zero-sized slice
    call mut_assumed_1d(a(1:0))
    if (any(a /= [1, 2, 3])) error stop 24

    ! 6. Assumed-shape 2D integer
    m2 = reshape([1, 2, 3, 4], [2, 2])
    call mut_assumed_2d(m2)
    if (m2(1, 1) /= 1 .or. m2(2, 1) /= 2 .or. m2(1, 2) /= 3 .or. m2(2, 2) /= 4) error stop 25

    ! 7. Real assumed-shape
    r = [1.0, 2.0, 3.0]
    call mut_real(r)
    if (abs(r(1) - 1.0) > 1e-6 .or. abs(r(2) - 2.0) > 1e-6 .or. abs(r(3) - 3.0) > 1e-6) error stop 26

    ! 8. Character assumed-length assumed-shape
    c = ["aaaa", "bbbb"]
    call mut_char_assumed(c)
    if (c(1) /= "aaaa" .or. c(2) /= "bbbb") error stop 27

    ! 9. Character fixed-length explicit-shape
    c = ["aaaa", "bbbb"]
    call mut_char_fixed(c)
    if (c(1) /= "aaaa" .or. c(2) /= "bbbb") error stop 28

    ! 10. Character assumed-length explicit-shape
    c = ["aaaa", "bbbb"]
    call mut_char_explicit_assumed_len(c)
    if (c(1) /= "aaaa" .or. c(2) /= "bbbb") error stop 29

    ! 11. Derived type with allocatable component (assumed-shape & explicit-shape)
    allocate(b(1)%vals(2), b(2)%vals(2))
    b(1)%id = 1; b(1)%vals = [10, 20]
    b(2)%id = 2; b(2)%vals = [30, 40]
    call mut_derived_assumed(b)
    if (b(1)%id /= 1 .or. any(b(1)%vals /= [10, 20])) error stop 30
    call mut_derived_explicit(b)
    if (b(2)%id /= 2 .or. any(b(2)%vals /= [30, 40])) error stop 31

    ! 12. Custom lower bound
    a = [1, 2, 3]
    call mut_custom_lbound(a)
    if (any(a /= [1, 2, 3])) error stop 32

    ! 13. Optional VALUE array (absent and present)
    call mut_optional(was_present=was_present)
    if (was_present) error stop 33
    a = [1, 2, 3]
    call mut_optional(a, was_present)
    if (.not. was_present) error stop 34
    if (any(a /= [1, 2, 3])) error stop 35

    ! 14. Aliasing between intent(in), value and intent(inout)
    a = [1, 2, 3]
    call check_alias(a, a)
    if (any(a /= [10, 20, 30])) error stop 36

    ! 15. Passing VALUE array to inout helper and mutating in nested subroutine
    a = [1, 2, 3]
    call mut_via_helper_and_nested(a, a)
    if (any(a /= [1, 2, 3])) error stop 37

    print *, "ok"
end program value_array_dummy_01
