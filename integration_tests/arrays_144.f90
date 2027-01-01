program arrays_144
    use arrays_144_mod, only: writer_1d_i8, writer_2d_i8, writer_1d_i4, &
        writer_dims_first, writer_fn, writer_where_fn, chained_deps
    implicit none
    real(8) :: arr1(3) = [1.0d0, 2.0d0, 3.0d0]
    real(8) :: arr2(2, 3)
    integer(8) :: d0(0:2)
    integer :: b0(0:1)
    integer :: calls

    arr2 = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0], [2, 3])
    calls = 0

    call caller_1d(arr1)
    call caller_2d(arr2)

    ! Non-default lower bound passed to assumed-size dims(*)
    d0(0) = 3_8
    d0(1) = 99_8
    d0(2) = 99_8
    call writer_1d_i8(arr1, d0)

    ! Chained dependent dummy bounds with non-default lower bound on b
    b0(0) = 3
    b0(1) = 99
    call chained_deps(arr1, b0, 2)

    print *, "ok"
contains
    function get_dims(a) result(d)
        real(8), intent(in) :: a(:)
        integer(8) :: d(1)
        calls = calls + 1
        d(1) = size(a, kind=8)
    end function get_dims

    subroutine caller_1d(a)
        real(8), intent(in) :: a(:)
        real(8) :: v, out(3)
        logical :: mask(3)

        call writer_1d_i8(a, shape(a, kind=8))
        call writer_1d_i4(a, shape(a))
        call writer_dims_first(shape(a, kind=8), a)

        v = writer_fn(a, shape(a, kind=8))
        if (abs(v - 3.0d0) > 1.0d-12) error stop 20

        calls = 0
        call writer_1d_i8(a, get_dims(a))
        if (calls /= 1) error stop 21

        mask = .true.
        out = 0.0d0
        where (mask)
            out = writer_where_fn(a, shape(a, kind=8))
        end where
        if (abs(out(1) - 3.0d0) > 1.0d-12) error stop 22
    end subroutine caller_1d

    subroutine caller_2d(a)
        real(8), intent(in) :: a(:, :)
        call writer_2d_i8(a, shape(a, kind=8))
    end subroutine caller_2d
end program arrays_144
