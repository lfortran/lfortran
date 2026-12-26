! A type(c_ptr) dummy without VALUE of a bind(c) procedure is a `void **` in C.
module c_ptr_bindc_dummy_01_m
    use iso_c_binding
    implicit none
    type :: handle_t
        integer :: id = 0
        type(c_ptr) :: ptr = c_null_ptr
    end type
    interface
        integer(c_int) function c_deref(p) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), intent(in) :: p
        end function
        integer(c_int) function c_deref_target(p) bind(c, name="c_deref")
            import :: c_ptr, c_int
            type(c_ptr), intent(in), target :: p
        end function
        integer(c_int) function c_deref_any(p) bind(c, name="c_deref")
            import :: c_ptr, c_int
            type(c_ptr) :: p
        end function
        integer(c_int) function c_deref_optional(p) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), intent(in), optional :: p
        end function
        integer(c_int) function c_deref_value(p) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), value :: p
        end function
        integer(c_int) function c_call_fortran(p) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), value :: p
        end function
        integer(c_int) function c_call(f, x) bind(c)
            import :: c_funptr, c_int
            type(c_funptr), intent(in) :: f
            integer(c_int), value :: x
        end function
    end interface
contains
    integer(c_int) function f_deref(p) bind(c)
        type(c_ptr), intent(in) :: p
        integer(c_int), pointer :: i
        f_deref = -1
        if (.not. c_associated(p)) return
        call c_f_pointer(p, i)
        f_deref = i
    end function

    integer(c_int) function f_deref_any(p) bind(c)
        type(c_ptr) :: p
        integer(c_int), pointer :: i
        f_deref_any = -1
        if (.not. c_associated(p)) return
        call c_f_pointer(p, i)
        f_deref_any = i
    end function

    ! A dummy argument that is passed on
    integer function forward_in(p) result(r)
        type(c_ptr), intent(in) :: p
        type(c_ptr) :: q
        q = p
        r = c_deref(p) + f_deref(p) + c_deref_value(p) + c_deref(q)
    end function

    integer function forward_value(p) result(r)
        type(c_ptr), value :: p
        r = c_deref(p) + f_deref(p) + f_deref_any(p) + c_deref_any(p)
    end function

    integer(c_int) function forward_bindc(p) bind(c) result(r)
        type(c_ptr), intent(in) :: p
        type(handle_t) :: h
        h = handle_t(1, p)
        r = c_deref(p) + f_deref(p) + c_deref_value(p) + f_deref(h%ptr)
    end function

    integer(c_int) function twice(x) bind(c)
        integer(c_int), value :: x
        twice = 2*x
    end function

    function address(i) result(p)
        integer(c_int), intent(in), target :: i
        type(c_ptr) :: p
        p = c_loc(i)
    end function
end module

program c_ptr_bindc_dummy_01
    use c_ptr_bindc_dummy_01_m
    implicit none
    integer(c_int), target :: t = 42
    type(c_ptr) :: q, a(3)
    type(c_ptr), pointer :: pq
    type(c_ptr), allocatable :: al
    type(c_funptr) :: f
    type(handle_t) :: h, ha(2)

    q = c_loc(t)
    a = c_null_ptr
    a(2) = q
    h%ptr = q
    ha(2)%ptr = q
    allocate(pq, al)
    pq = q
    al = q

    ! A C procedure
    if (c_deref(q) /= 42) error stop 1
    if (c_deref(a(2)) /= 42) error stop 2
    if (c_deref(h%ptr) /= 42) error stop 3
    if (c_deref(ha(2)%ptr) /= 42) error stop 4
    if (c_deref(pq) /= 42) error stop 5
    if (c_deref(al) /= 42) error stop 6
    if (c_deref(c_loc(t)) /= 42) error stop 7
    if (c_deref(address(t)) /= 42) error stop 8
    if (c_deref(c_null_ptr) /= -1) error stop 9
    if (c_deref(a(1)) /= -1) error stop 10
    if (c_deref_target(q) /= 42) error stop 11
    if (c_deref_any(q) /= 42) error stop 12
    if (c_deref_any(h%ptr) /= 42) error stop 13
    if (c_deref_any(c_loc(t)) /= 42) error stop 14
    if (c_deref_optional(h%ptr) /= 42) error stop 15
    if (c_deref_optional() /= -2) error stop 16
    if (c_deref_value(h%ptr) /= 42) error stop 17
    if (c_deref_value(a(2)) /= 42) error stop 18

    ! A Fortran procedure
    if (f_deref(q) /= 42) error stop 21
    if (f_deref(a(2)) /= 42) error stop 22
    if (f_deref(h%ptr) /= 42) error stop 23
    if (f_deref(ha(2)%ptr) /= 42) error stop 24
    if (f_deref(pq) /= 42) error stop 25
    if (f_deref(al) /= 42) error stop 26
    if (f_deref(c_loc(t)) /= 42) error stop 27
    if (f_deref(address(t)) /= 42) error stop 28
    if (f_deref(c_null_ptr) /= -1) error stop 29
    if (f_deref_any(q) /= 42) error stop 30
    if (f_deref_any(c_loc(t)) /= 42) error stop 31
    if (f_deref_any(c_null_ptr) /= -1) error stop 32

    ! Fortran procedures called from C, and dummy arguments passed on
    if (c_call_fortran(q) /= 42 + 42 + 4*42) error stop 41
    if (forward_in(q) /= 4*42) error stop 42
    if (forward_in(h%ptr) /= 4*42) error stop 43
    if (forward_value(q) /= 4*42) error stop 44
    if (forward_bindc(a(2)) /= 4*42) error stop 45

    f = c_funloc(twice)
    if (c_call(f, 4_c_int) /= 8) error stop 51
    if (c_call(c_funloc(twice), 5_c_int) /= 10) error stop 52
    deallocate(pq, al)
    print *, "ok"
end program
