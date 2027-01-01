program separate_compilation_procedure_pointer_03
    use, intrinsic :: iso_c_binding, only: c_funloc, c_float
    use separate_compilation_procedure_pointer_03a_mod, only: func_holder
    implicit none

    type(func_holder) :: obj
    complex :: r
    complex(c_float) :: rc

    if (associated(obj%f)) error stop 1
    if (associated(obj%g)) error stop 2
    if (associated(obj%fp_after)) error stop 3
    if (associated(obj%fp_before)) error stop 4
    if (associated(obj%fc)) error stop 5

    obj%f => impl_sub
    obj%g => impl_sub
    obj%fp_after => impl_sub
    obj%fp_before => impl_sub
    call obj%init_cptr(c_funloc(impl_c_sub))

    if (.not. associated(obj%f)) error stop 6
    if (.not. associated(obj%g)) error stop 7
    if (.not. associated(obj%fp_after)) error stop 8
    if (.not. associated(obj%fp_before)) error stop 9
    if (.not. associated(obj%fc)) error stop 10

    call obj%f(2.0, r)
    if (abs(r - cmplx(2.0, 4.0)) > 1.0e-5) error stop 11

    r = obj%eval_f(3.0)
    if (abs(r - cmplx(3.0, 6.0)) > 1.0e-5) error stop 12

    call obj%g(4.0, r)
    if (abs(r - cmplx(4.0, 8.0)) > 1.0e-5) error stop 13

    call obj%fp_after(5.0, r)
    if (abs(r - cmplx(5.0, 10.0)) > 1.0e-5) error stop 14

    call obj%fp_before(6.0, r)
    if (abs(r - cmplx(6.0, 12.0)) > 1.0e-5) error stop 15

    rc = obj%eval_fc(3.0_c_float)
    if (abs(rc - cmplx(3.0_c_float, -6.0_c_float)) > 1.0e-5) error stop 16

    call obj%fc(4.0_c_float, rc)
    if (abs(rc - cmplx(4.0_c_float, -8.0_c_float)) > 1.0e-5) error stop 17

    print *, "ok"

contains

    subroutine impl_sub(x, r)
        real, intent(in) :: x
        complex, intent(out) :: r
        r = cmplx(x, 2.0 * x)
    end subroutine

    subroutine impl_c_sub(x, r) bind(c)
        real(c_float), intent(in) :: x
        complex(c_float), intent(out) :: r
        r = cmplx(x, -2.0_c_float * x)
    end subroutine

end program separate_compilation_procedure_pointer_03
