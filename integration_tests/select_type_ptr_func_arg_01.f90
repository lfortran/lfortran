module select_type_ptr_func_arg_01_mod
    implicit none

    type :: box_t
        integer :: ival = 42
        real :: rval = 2.5
        logical :: lval = .true.
        complex :: cval = (1.0, 2.0)
        integer, pointer :: iptr => null()
    contains
        procedure :: get_int_ptr
    end type

contains

    function get_int_ptr(this) result(p)
        class(box_t), target, intent(in) :: this
        integer, pointer :: p
        p => this%ival
    end function

    function f_int_ptr(x) result(p)
        integer, target, intent(in) :: x
        integer, pointer :: p
        p => x
    end function

    function f_real_ptr(x) result(p)
        real, target, intent(in) :: x
        real, pointer :: p
        p => x
    end function

    function f_log_ptr(x) result(p)
        logical, target, intent(in) :: x
        logical, pointer :: p
        p => x
    end function

    function f_cmplx_ptr(x) result(p)
        complex, target, intent(in) :: x
        complex, pointer :: p
        p => x
    end function

    subroutine check_poly(x, expected_kind)
        class(*), intent(in) :: x
        integer, intent(in) :: expected_kind
        select type (x)
        type is (integer)
            if (expected_kind /= 1) error stop 1
            if (x /= 42) error stop 2
        type is (real)
            if (expected_kind /= 2) error stop 3
            if (abs(x - 2.5) > 1e-5) error stop 4
        type is (logical)
            if (expected_kind /= 3) error stop 5
            if (.not. x) error stop 6
        type is (complex)
            if (expected_kind /= 4) error stop 7
            if (abs(x - (1.0, 2.0)) > 1e-5) error stop 8
        class default
            error stop 99
        end select
    end subroutine

end module

program select_type_ptr_func_arg_01
    use select_type_ptr_func_arg_01_mod
    implicit none

    type(box_t), target :: b
    integer, target :: i = 42
    real, target :: r = 2.5
    logical, target :: l = .true.
    complex, target :: c = (1.0, 2.0)
    integer, pointer :: p

    p => i
    b%iptr => b%ival

    call check_poly(b%get_int_ptr(), 1)
    call check_poly(f_int_ptr(i), 1)
    call check_poly(f_real_ptr(r), 2)
    call check_poly(f_log_ptr(l), 3)
    call check_poly(f_cmplx_ptr(c), 4)
    call check_poly(p, 1)
    call check_poly(b%iptr, 1)
    print *, "ok"
end program
