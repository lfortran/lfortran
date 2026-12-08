! An assumed-shape type(*) dummy of a bind(c) procedure gets a C descriptor
! whose base_addr is the address of the actual's first element, with the
! actual's elem_len and byte strides (#17315).
module assumed_type_bindc_desc_01_mod
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr, c_size_t, &
        c_intptr_t, c_loc, c_f_pointer
    implicit none
    interface
        integer(c_int) function check1(x, first, elem_len, rank, extent, sm) &
                bind(c, name='assumed_type_bindc_desc_01_check')
            import :: c_int, c_ptr, c_size_t, c_intptr_t
            type(*), intent(in) :: x(:)
            type(c_ptr), value :: first
            integer(c_size_t), value :: elem_len
            integer(c_int), value :: rank
            integer(c_intptr_t), intent(in) :: extent(*), sm(*)
        end function
        integer(c_int) function check2(x, first, elem_len, rank, extent, sm) &
                bind(c, name='assumed_type_bindc_desc_01_check')
            import :: c_int, c_ptr, c_size_t, c_intptr_t
            type(*), intent(in) :: x(:,:)
            type(c_ptr), value :: first
            integer(c_size_t), value :: elem_len
            integer(c_int), value :: rank
            integer(c_intptr_t), intent(in) :: extent(*), sm(*)
        end function
        integer(c_int) function check_rank(x, first, elem_len, rank, extent, sm) &
                bind(c, name='assumed_type_bindc_desc_01_check')
            import :: c_int, c_ptr, c_size_t, c_intptr_t
            type(*), intent(in) :: x(..)
            type(c_ptr), value :: first
            integer(c_size_t), value :: elem_len
            integer(c_int), value :: rank
            integer(c_intptr_t), intent(in) :: extent(*), sm(*)
        end function
        integer(c_int) function check_int(x, first, elem_len, rank, extent, sm) &
                bind(c, name='assumed_type_bindc_desc_01_check')
            import :: c_int, c_ptr, c_size_t, c_intptr_t
            integer(c_int), intent(in) :: x(:)
            type(c_ptr), value :: first
            integer(c_size_t), value :: elem_len
            integer(c_int), value :: rank
            integer(c_intptr_t), intent(in) :: extent(*), sm(*)
        end function
        real(c_double) function sum1(x) bind(c, name='assumed_type_bindc_desc_01_sum')
            import :: c_double
            type(*), intent(in) :: x(:)
        end function
        real(c_double) function sum2(x) bind(c, name='assumed_type_bindc_desc_01_sum')
            import :: c_double
            type(*), intent(in) :: x(:,:)
        end function
        integer(c_int) function from_c() bind(c, name='assumed_type_bindc_desc_01_from_c')
            import :: c_int
        end function
        integer(c_int) function info_from_c() &
                bind(c, name='assumed_type_bindc_desc_01_info_from_c')
            import :: c_int
        end function
    end interface
contains

    ! A typed assumed-shape dummy passed to a bind(c) type(*) one
    real(c_double) function fwd_int(x)
        integer(c_int), intent(in) :: x(:)
        fwd_int = sum1(x)
    end function

    ! A bind(c) procedure with a contiguous type(*) assumed-shape dummy,
    ! called from Fortran and from C
    integer(c_int) function sum_c(x) bind(c, name='assumed_type_bindc_desc_01_sum_c')
        type(*), intent(in), target :: x(:)
        integer(c_int), pointer :: p(:)
        if (size(x) /= 3) error stop 100
        call c_f_pointer(c_loc(x), p, [size(x)])
        sum_c = sum(p)
    end function

    ! Bind(c) procedures with type(*) assumed-shape dummies, called from
    ! Fortran and from C: 1000 * the first element + 10 * the extents
    ! (100 * the first one for rank 2), plus 1 if contiguous
    integer(c_int) function info1(x) bind(c, name='assumed_type_bindc_desc_01_info1')
        type(*), intent(in), target :: x(:)
        integer(c_int), pointer :: p
        call c_f_pointer(c_loc(x), p)
        info1 = p * 1000 + size(x) * 10
        if (is_contiguous(x)) info1 = info1 + 1
    end function

    integer(c_int) function info2(x) bind(c, name='assumed_type_bindc_desc_01_info2')
        type(*), intent(in), target :: x(:,:)
        integer(c_int), pointer :: p
        call c_f_pointer(c_loc(x), p)
        info2 = p * 1000 + size(x, 1) * 100 + size(x, 2) * 10
        if (is_contiguous(x)) info2 = info2 + 1
    end function

    ! -1 if x is absent
    integer(c_int) function info_opt(x) bind(c, name='assumed_type_bindc_desc_01_info_opt')
        type(*), intent(in), optional, target :: x(:)
        integer(c_int), pointer :: p
        info_opt = -1
        if (.not. present(x)) return
        call c_f_pointer(c_loc(x), p)
        info_opt = p * 1000 + size(x) * 10
        if (is_contiguous(x)) info_opt = info_opt + 1
    end function

end module

program assumed_type_bindc_desc_01
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_size_t, &
        c_intptr_t, c_loc
    use assumed_type_bindc_desc_01_mod
    implicit none
    integer(c_int), target :: a(3) = [8, 9, 10]
    integer(c_int), target :: b(6) = [1, 2, 3, 4, 5, 6]
    integer(c_int), target :: m(3, 2)
    real(c_double), target :: r(4) = [1.5d0, 2.5d0, 3.5d0, 4.5d0]
    integer(c_int), allocatable, target :: al(:)
    integer(c_int), pointer :: p(:)
    integer(c_int), target :: v(12), w(3, 4)
    integer :: k

    m = reshape([1, 2, 3, 4, 5, 6], [3, 2])
    v = [(k, k = 1, 12)]
    w = reshape(v, [3, 4])

    ! The case of the issue: a whole integer(c_int) array
    if (check1(a, c_loc(a(1)), 4_c_size_t, 1, [3_c_intptr_t], &
        [4_c_intptr_t]) /= 1) error stop 1
    if (sum1(a) /= 27) error stop 2

    ! real(c_double)
    if (check1(r, c_loc(r(1)), 8_c_size_t, 1, [4_c_intptr_t], &
        [8_c_intptr_t]) /= 1) error stop 3
    if (sum1(r) /= 12) error stop 4

    ! A rank-2 array
    if (check2(m, c_loc(m(1, 1)), 4_c_size_t, 2, [3_c_intptr_t, 2_c_intptr_t], &
        [4_c_intptr_t, 12_c_intptr_t]) /= 1) error stop 5
    if (sum2(m) /= 21) error stop 6

    ! A non-contiguous section
    if (check1(b(1:5:2), c_loc(b(1)), 4_c_size_t, 1, [3_c_intptr_t], &
        [8_c_intptr_t]) /= 1) error stop 7
    if (sum1(b(2:6:2)) /= 12) error stop 8
    if (sum2(m(2:3, :)) /= 16) error stop 9

    ! Allocatable and pointer actuals
    allocate(al(4))
    al = [10, 20, 30, 40]
    if (check1(al, c_loc(al(1)), 4_c_size_t, 1, [4_c_intptr_t], &
        [4_c_intptr_t]) /= 1) error stop 10
    if (sum1(al) /= 100) error stop 11
    p => b(2:6:2)
    if (check1(p, c_loc(b(2)), 4_c_size_t, 1, [3_c_intptr_t], &
        [8_c_intptr_t]) /= 1) error stop 12
    if (sum1(p) /= 12) error stop 13

    ! Assumed-shape actuals forwarded from a Fortran dummy
    if (fwd_int(a) /= 27) error stop 14
    if (fwd_int(b(1:5:2)) /= 9) error stop 15

    ! A Fortran bind(c) procedure with a type(*) assumed-shape dummy
    if (sum_c(a) /= 27) error stop 16
    if (sum_c(m(:, 2)) /= 15) error stop 17
    if (from_c() /= 9) error stop 18

    ! A typed assumed-shape and a type(*) assumed-rank dummy
    if (check_int(a, c_loc(a(1)), 4_c_size_t, 1, [3_c_intptr_t], &
        [4_c_intptr_t]) /= 1) error stop 19
    if (check_rank(b(1:5:2), c_loc(b(1)), 4_c_size_t, 1, [3_c_intptr_t], &
        [8_c_intptr_t]) /= 1) error stop 20

    ! Size, contiguity and first element of the type(*) dummy of a Fortran
    ! bind(c) procedure: whole arrays and sections, rank 1 and 2, optional
    if (info1(v) /= 1121) error stop 21
    if (info1(v(2:11:3)) /= 2040) error stop 22
    if (info2(w) /= 1341) error stop 23
    if (info2(w(:, 2:3)) /= 4321) error stop 24
    if (info2(w(1:2, :)) /= 1240) error stop 25
    if (info2(w(2:3, 1:4:2)) /= 2220) error stop 26
    if (info_opt() /= -1) error stop 27
    if (info_opt(v) /= 1121) error stop 28
    if (info_opt(v(2:11:3)) /= 2040) error stop 29
    ! The same, called from C
    if (info_from_c() /= 1) error stop 30

    print *, 'ok'
end program
