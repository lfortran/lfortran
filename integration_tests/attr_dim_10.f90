! Fortran 2018 Section 8.5.8.1: an array-spec in an entity-decl overrides
! the array-spec in a DIMENSION attribute in the same type-declaration-stmt.
program attr_dim_10
    implicit none
    type :: dt_dim_override
        integer, dimension(10) :: a, b(5)
    end type dt_dim_override
    type(dt_dim_override) :: dt
    real(8) :: a1(5), a2(2, 3), out2(2, 3), small(3)
    character(len=3) :: c_arr(2)
    integer, dimension(10) :: d1, d2(5)
    integer :: i, j

    if (size(d1) /= 10) error stop 1
    if (size(d2) /= 5) error stop 2
    if (size(dt%a) /= 10) error stop 4
    if (size(dt%b) /= 5) error stop 5

    a1 = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    do j = 1, 3
        do i = 1, 2
            a2(i, j) = dble(i + 10 * j)
        end do
    end do
    small = [7.0d0, 8.0d0, 9.0d0]

    call check_assumed_shape_override(a1, a2, out2)
    if (abs(out2(2, 3) - 64.0d0) > 1.0d-12) error stop 3

    call check_mixed_entities(small, a2, a1)
    call check_explicit_to_assumed_size(small)
    call check_assumed_rank_override(a1, a2)
    call check_explicit_to_assumed_rank(a2)
    c_arr = ["abc", "def"]
    call check_char_override(c_arr)
    call check_dummy_and_local(small)

    print *, "ok"
contains
    subroutine check_assumed_shape_override(x, y, z)
        real(8), dimension(*), intent(in) :: x(:)
        real(8), dimension(*), intent(in) :: y(:,:)
        real(8), dimension(*), intent(out) :: z(:,:)
        if (size(x, 1) /= 5) error stop 10
        if (abs(sum(x) - 15.0d0) > 1.0d-12) error stop 11
        if (size(y, 1) /= 2 .or. size(y, 2) /= 3) error stop 12
        if (size(z, 1) /= 2 .or. size(z, 2) /= 3) error stop 13
        z = 2.0d0 * y
    end subroutine check_assumed_shape_override

    subroutine check_mixed_entities(a, b, c)
        real(8), dimension(*), intent(in) :: a, b(2, 3), c(:)
        if (abs(a(3) - 9.0d0) > 1.0d-12) error stop 20
        if (size(b, 1) /= 2 .or. size(b, 2) /= 3) error stop 21
        if (abs(b(2, 3) - 32.0d0) > 1.0d-12) error stop 22
        if (size(c, 1) /= 5) error stop 23
        if (abs(c(5) - 5.0d0) > 1.0d-12) error stop 24
    end subroutine check_mixed_entities

    subroutine check_explicit_to_assumed_size(x)
        real(8), dimension(10), intent(in) :: x(*)
        if (abs(x(1) + x(2) + x(3) - 24.0d0) > 1.0d-12) error stop 30
    end subroutine check_explicit_to_assumed_size

    subroutine check_assumed_rank_override(a, y)
        real(8), dimension(..), intent(in) :: a, y(:,:)
        if (rank(a) /= 1) error stop 40
        if (size(y, 1) /= 2 .or. size(y, 2) /= 3) error stop 41
        if (abs(y(1, 2) - 21.0d0) > 1.0d-12) error stop 42
    end subroutine check_assumed_rank_override

    subroutine check_explicit_to_assumed_rank(x)
        real(8), dimension(10), intent(in) :: x(..)
        if (rank(x) /= 2) error stop 45
    end subroutine check_explicit_to_assumed_rank

    subroutine check_char_override(c)
        character(len=*), dimension(*), intent(in) :: c(:)
        if (size(c, 1) /= 2) error stop 46
        if (c(1) /= "abc" .or. c(2) /= "def") error stop 47
    end subroutine check_char_override

    subroutine check_dummy_and_local(a)
        real(8), dimension(*) :: a, loc(4)
        loc = [1.0d0, 2.0d0, 3.0d0, 4.0d0]
        if (size(loc) /= 4) error stop 50
        if (abs(sum(loc) + a(1) - 17.0d0) > 1.0d-12) error stop 51
    end subroutine check_dummy_and_local
end program attr_dim_10
