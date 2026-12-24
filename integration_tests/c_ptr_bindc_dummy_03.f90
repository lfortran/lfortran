! TARGET type(c_ptr) dummies of bind(c) procedures passed to POINTER dummies
module c_ptr_bindc_dummy_03_m
    use iso_c_binding
    implicit none
    type(c_ptr), pointer :: kept => null()
contains
    integer function item(q) result(r)
        type(c_ptr), pointer, intent(in) :: q
        integer(c_int), pointer :: i
        call c_f_pointer(q, i)
        r = i
    end function

    subroutine keep(q)
        type(c_ptr), pointer, intent(in) :: q
        kept => q
    end subroutine

    integer(c_int) function from_in(w) bind(c) result(r)
        type(c_ptr), target, intent(in) :: w
        r = item(w)
        call keep(w)
        if (.not. associated(kept, w)) error stop 1
    end function

    integer(c_int) function from_inout(w) bind(c) result(r)
        type(c_ptr), target, intent(inout) :: w
        r = item(w)
        call keep(w)
    end function

    integer(c_int) function from_unspecified(w) bind(c) result(r)
        type(c_ptr), target :: w
        r = item(w)
        call keep(w)
    end function

    integer(c_int) function from_value(w) bind(c) result(r)
        type(c_ptr), target, value :: w
        r = item(w)
    end function

    ! The same without bind(c)
    integer function from_ordinary(w) result(r)
        type(c_ptr), target, intent(in) :: w
        r = item(w)
        call keep(w)
    end function
end module

program c_ptr_bindc_dummy_03
    use c_ptr_bindc_dummy_03_m
    implicit none
    integer(c_int), target :: t(2) = [5, 6]
    type(c_ptr), target :: p, q

    p = c_loc(t(1))
    q = c_loc(t(2))
    if (from_in(p) /= 5) error stop 11
    if (.not. associated(kept, p)) error stop 12
    if (from_inout(q) /= 6) error stop 13
    if (.not. associated(kept, q)) error stop 14
    if (from_unspecified(p) /= 5) error stop 15
    if (.not. associated(kept, p)) error stop 16
    if (from_value(q) /= 6) error stop 17
    if (from_ordinary(q) /= 6) error stop 18
    if (.not. associated(kept, q)) error stop 19
    ! The kept pointer refers to the variable, not to a copy
    q = p
    if (item(kept) /= 5) error stop 20
    print *, "ok"
end program
