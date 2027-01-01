module select_type_80_mod
    implicit none

    type :: t_opt
        real(4), allocatable :: r4(:)
        real(8), allocatable :: r8(:)
        integer, allocatable :: ival(:)
        logical, allocatable :: lval(:)
    end type t_opt

contains

    subroutine fill_default_real(val, n)
        integer, intent(in) :: n
        class(*), intent(inout) :: val(n)
        real :: src(n)
        integer :: j
        do j = 1, n
            src(j) = real(j) * 10.0
        end do
        select type(val)
        type is (real)
            val = src
        class default
            error stop 1
        end select
    end subroutine fill_default_real

    function get_default_real_arr(n) result(res)
        integer, intent(in) :: n
        real :: res(n)
        res = -1.0
        call fill_default_real(res, n)
    end function get_default_real_arr

    subroutine fill_explicit_from_opt(val, n, opt)
        integer, intent(in) :: n
        class(*), intent(inout) :: val(n)
        type(t_opt), intent(in) :: opt
        select type(val)
        type is (real(4))
            val = opt%r4
        type is (real(8))
            val = opt%r8
        type is (integer)
            val = opt%ival
        type is (logical)
            val = opt%lval
        class default
            error stop 2
        end select
    end subroutine fill_explicit_from_opt

    subroutine fill_explicit_assoc(val, n, opt)
        integer, intent(in) :: n
        class(*), intent(inout) :: val(n)
        type(t_opt), intent(in) :: opt
        integer :: j
        select type(v => val)
        type is (real(4))
            do j = 1, n
                v(j) = v(j) + opt%r4(j)
            end do
        type is (real(8))
            v = v + opt%r8
        type is (integer)
            v = v + opt%ival
        type is (logical)
            v = .not. opt%lval
        class default
            error stop 3
        end select
    end subroutine fill_explicit_assoc

    subroutine fill_assumed_from_opt(val, opt)
        class(*), intent(inout) :: val(:)
        type(t_opt), intent(in) :: opt
        select type(val)
        type is (real(4))
            val = opt%r4
        type is (real(8))
            val = opt%r8
        type is (integer)
            val = opt%ival
        type is (logical)
            val = opt%lval
        class default
            error stop 4
        end select
    end subroutine fill_assumed_from_opt

    function get_r8_arr(n, opt) result(res)
        integer, intent(in) :: n
        type(t_opt), intent(in) :: opt
        real(8) :: res(n)
        res = -1.0d0
        call fill_explicit_from_opt(res, n, opt)
    end function get_r8_arr

    function get_int_arr(n, opt) result(res)
        integer, intent(in) :: n
        type(t_opt), intent(in) :: opt
        integer :: res(n)
        res = -1
        call fill_explicit_from_opt(res, n, opt)
    end function get_int_arr

    function get_log_arr(n, opt) result(res)
        integer, intent(in) :: n
        type(t_opt), intent(in) :: opt
        logical :: res(n)
        res = .false.
        call fill_explicit_from_opt(res, n, opt)
    end function get_log_arr

end module select_type_80_mod

program select_type_80
    use select_type_80_mod
    implicit none

    type(t_opt) :: opt
    real, allocatable :: a(:,:)
    real(4) :: r4_fixed(5)
    real(8), allocatable :: r8_alloc(:)
    real(8) :: r8_res(5)
    integer :: i_res(5)
    logical :: l_res(5)
    integer :: i

    allocate(opt%r4(5), opt%r8(5), opt%ival(5), opt%lval(5))
    opt%r4 = [1.5_4, 2.5_4, 3.5_4, 4.5_4, 5.5_4]
    opt%r8 = [10.25d0, 20.25d0, 30.25d0, 40.25d0, 50.25d0]
    opt%ival = [11, 22, 33, 44, 55]
    opt%lval = [.true., .false., .true., .false., .true.]

    ! 1. Explicit-shape function return assigned to array section in loop
    allocate(a(6, 2))
    a = 0.0
    do i = 1, 2
        a(1:5, i) = get_default_real_arr(5)
        if (any(abs(a(1:5, i) - [10.0, 20.0, 30.0, 40.0, 50.0]) > 1.0e-5)) error stop 10
        if (abs(a(6, i)) > 1.0e-5) error stop 11
    end do

    ! 2. Explicit-shape class(*) with real(8), integer, logical from allocatable RHS
    r8_res = get_r8_arr(5, opt)
    if (any(abs(r8_res - opt%r8) > 1.0d-12)) error stop 12

    i_res = get_int_arr(5, opt)
    if (any(i_res /= opt%ival)) error stop 13

    l_res = get_log_arr(5, opt)
    if (any(l_res .neqv. opt%lval)) error stop 14

    ! 3. Fixed-size actual passed to explicit-shape class(*) dummy
    r4_fixed = -1.0_4
    call fill_explicit_from_opt(r4_fixed, 5, opt)
    if (any(abs(r4_fixed - opt%r4) > 1.0e-5_4)) error stop 15

    ! 4. Allocatable actual passed to explicit-shape class(*) dummy
    allocate(r8_alloc(5))
    r8_alloc = -2.0d0
    call fill_explicit_from_opt(r8_alloc, 5, opt)
    if (any(abs(r8_alloc - opt%r8) > 1.0d-12)) error stop 16

    ! 5. Read + write via select type(v => val)
    call fill_explicit_assoc(r4_fixed, 5, opt)
    if (any(abs(r4_fixed - 2.0_4 * opt%r4) > 1.0e-5_4)) error stop 17

    call fill_explicit_assoc(r8_res, 5, opt)
    if (any(abs(r8_res - 2.0d0 * opt%r8) > 1.0d-12)) error stop 18

    call fill_explicit_assoc(i_res, 5, opt)
    if (any(i_res /= 2 * opt%ival)) error stop 19

    call fill_explicit_assoc(l_res, 5, opt)
    if (any(l_res .neqv. (.not. opt%lval))) error stop 20

    ! 6. Assumed-shape class(*) dummy with real(4), real(8), integer, logical
    r4_fixed = 0.0_4
    call fill_assumed_from_opt(r4_fixed, opt)
    if (any(abs(r4_fixed - opt%r4) > 1.0e-5_4)) error stop 21

    r8_alloc = 0.0d0
    call fill_assumed_from_opt(r8_alloc, opt)
    if (any(abs(r8_alloc - opt%r8) > 1.0d-12)) error stop 22

    i_res = 0
    call fill_assumed_from_opt(i_res, opt)
    if (any(i_res /= opt%ival)) error stop 23

    l_res = .false.
    call fill_assumed_from_opt(l_res, opt)
    if (any(l_res .neqv. opt%lval)) error stop 24

    print *, "ok"
end program select_type_80
