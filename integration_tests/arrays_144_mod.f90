module arrays_144_mod
    implicit none
contains
    subroutine writer_1d_i8(buf, dims)
        integer(8), intent(in) :: dims(*)
        real(8), intent(in) :: buf(dims(1))
        if (dims(1) /= 3_8) error stop 1
        if (abs(buf(1) - 1.0d0) > 1.0d-12) error stop 2
        if (abs(buf(3) - 3.0d0) > 1.0d-12) error stop 3
    end subroutine writer_1d_i8

    subroutine writer_2d_i8(buf, dims)
        integer(8), intent(in) :: dims(*)
        real(8), intent(in) :: buf(dims(1), dims(2))
        if (dims(1) /= 2_8 .or. dims(2) /= 3_8) error stop 4
        if (abs(buf(1, 1) - 1.0d0) > 1.0d-12) error stop 5
        if (abs(buf(2, 3) - 6.0d0) > 1.0d-12) error stop 6
    end subroutine writer_2d_i8

    subroutine writer_1d_i4(buf, dims)
        integer, intent(in) :: dims(*)
        real(8), intent(in) :: buf(dims(1))
        if (dims(1) /= 3) error stop 7
        if (abs(buf(3) - 3.0d0) > 1.0d-12) error stop 8
    end subroutine writer_1d_i4

    subroutine writer_dims_first(dims, buf)
        integer(8), intent(in) :: dims(*)
        real(8), intent(in) :: buf(dims(1))
        if (dims(1) /= 3_8) error stop 9
        if (abs(buf(3) - 3.0d0) > 1.0d-12) error stop 10
    end subroutine writer_dims_first

    real(8) function writer_fn(buf, dims) result(r)
        integer(8), intent(in) :: dims(*)
        real(8), intent(in) :: buf(dims(1))
        r = buf(dims(1))
    end function writer_fn

    pure real(8) function writer_where_fn(buf, dims) result(r)
        integer(8), intent(in) :: dims(1)
        real(8), intent(in) :: buf(dims(1))
        r = buf(dims(1))
    end function writer_where_fn

    subroutine chained_deps(c, b, a)
        integer, intent(in) :: a
        integer, intent(in) :: b(a)
        real(8), intent(in) :: c(b(1))
        if (b(1) /= 3) error stop 11
        if (abs(c(3) - 3.0d0) > 1.0d-12) error stop 12
    end subroutine chained_deps
end module arrays_144_mod
