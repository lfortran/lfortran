! Passing non-derived-type expressions such as `sizeof(x)`, `int(sizeof(x), 8)`,
! `c_sizeof(x)`, `is_contiguous(a)`, and `storage_size(obj)` to procedures with
! an implicit interface (and using `sizeof(x)` in an `associate` selector) must
! not fail or attach a spurious derived-type declaration (#19478).
module m_implicit_interface_sizeof_01
    implicit none
    type, abstract :: abs_t
        integer :: a
    end type
    type, extends(abs_t) :: conc_t
    end type
contains
    subroutine check_storage_size(obj, n_out)
        class(abs_t), intent(in) :: obj
        integer, intent(out) :: n_out
        external :: copy_i4
        call copy_i4(storage_size(obj), n_out)
    end subroutine
end module

program implicit_interface_sizeof_01
    use iso_c_binding, only: c_int, c_double, c_size_t, c_sizeof
    use m_implicit_interface_sizeof_01, only: conc_t, check_storage_size
    implicit none

    integer(c_int) :: x
    real(c_double) :: y
    integer(c_int), allocatable :: arr(:)
    type(conc_t) :: obj
    integer(c_size_t) :: res_sz
    integer(8) :: res_i8
    integer :: res_i4
    logical :: res_l
    external :: copy_size, copy_i8, copy_logical, copy_dt

    x = 1_c_int
    y = 2.0_c_double
    allocate(arr(3))
    arr = [1_c_int, 2_c_int, 3_c_int]
    obj%a = 42

    call copy_size(sizeof(x), res_sz)
    if (res_sz /= 4_c_size_t) error stop

    call copy_i8(int(sizeof(y), 8), res_i8)
    if (res_i8 /= 8_8) error stop

    call copy_size(c_sizeof(x), res_sz)
    if (res_sz /= 4_c_size_t) error stop

    call copy_size(c_sizeof(arr), res_sz)
    if (res_sz /= 12_c_size_t) error stop

    call copy_logical(is_contiguous(arr), res_l)
    if (.not. res_l) error stop

    call check_storage_size(obj, res_i4)
    if (res_i4 <= 0) error stop

    call copy_dt(obj, res_i4)
    if (res_i4 /= 42) error stop

    associate (sz => sizeof(y))
        if (sz /= 8_c_size_t) error stop
    end associate
end program implicit_interface_sizeof_01

subroutine copy_size(n, out)
    use iso_c_binding, only: c_size_t
    implicit none
    integer(c_size_t), intent(in) :: n
    integer(c_size_t), intent(out) :: out
    out = n
end subroutine

subroutine copy_i8(n, out)
    implicit none
    integer(8), intent(in) :: n
    integer(8), intent(out) :: out
    out = n
end subroutine

subroutine copy_i4(n, out)
    implicit none
    integer, intent(in) :: n
    integer, intent(out) :: out
    out = n
end subroutine

subroutine copy_logical(v, out)
    implicit none
    logical, intent(in) :: v
    logical, intent(out) :: out
    out = v
end subroutine

subroutine copy_dt(obj, out)
    use m_implicit_interface_sizeof_01, only: conc_t
    implicit none
    type(conc_t), intent(in) :: obj
    integer, intent(out) :: out
    out = obj%a
end subroutine
