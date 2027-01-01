! A type(c_ptr) or type(c_funptr) VALUE dummy of a bind(c) procedure is a
! local copy of the actual argument: assigning to it or passing it to a
! procedure that modifies it updates only the local copy without modifying
! the caller's actual argument or the memory it points to.
module c_ptr_27_mod
    use iso_c_binding, only: c_ptr, c_funptr, c_loc, c_funloc, &
        c_null_ptr, c_null_funptr, c_associated, c_f_pointer, &
        c_f_procpointer, c_int, c_double
    implicit none
    integer(c_int), target :: t1 = 10_c_int, t2 = 20_c_int

    abstract interface
        function int_fn_iface() result(r) bind(c)
            import :: c_int
            integer(c_int) :: r
        end function
    end interface
contains
    function fn1() result(r) bind(c)
        integer(c_int) :: r
        r = 1_c_int
    end function

    function fn2() result(r) bind(c)
        integer(c_int) :: r
        r = 2_c_int
    end function

    subroutine set_unspec(p)
        type(c_ptr) :: p
        p = c_loc(t2)
    end subroutine

    subroutine set_inout(p)
        type(c_ptr), intent(inout) :: p
        if (.not. c_associated(p, c_loc(t1))) error stop 1
        p = c_loc(t2)
    end subroutine

    subroutine set_out(p)
        type(c_ptr), intent(out) :: p
        p = c_loc(t2)
    end subroutine

    subroutine set_bindc_inout(p) bind(c)
        type(c_ptr), intent(inout) :: p
        if (.not. c_associated(p, c_loc(t1))) error stop 2
        p = c_loc(t2)
    end subroutine

    subroutine set_bindc_out(p) bind(c)
        type(c_ptr), intent(out) :: p
        p = c_loc(t2)
    end subroutine

    subroutine read_in(p, expected)
        type(c_ptr), intent(in) :: p
        integer(c_int), intent(in) :: expected
        integer(c_int), pointer :: ip
        call c_f_pointer(p, ip)
        if (ip /= expected) error stop 3
    end subroutine

    subroutine read_value(p, expected)
        type(c_ptr), value :: p
        integer(c_int), intent(in) :: expected
        integer(c_int), pointer :: ip
        call c_f_pointer(p, ip)
        if (ip /= expected) error stop 4
    end subroutine

    subroutine read_bindc_value(p, expected) bind(c)
        type(c_ptr), value :: p
        integer(c_int), value :: expected
        integer(c_int), pointer :: ip
        call c_f_pointer(p, ip)
        if (ip /= expected) error stop 5
    end subroutine

    subroutine read_bindc_in(p, expected) bind(c)
        type(c_ptr), intent(in) :: p
        integer(c_int), value :: expected
        integer(c_int), pointer :: ip
        call c_f_pointer(p, ip)
        if (ip /= expected) error stop 6
    end subroutine

    ! Assigning c_null_ptr must only modify the local copy, not write through p.
    subroutine null_local_copy(p) bind(c, name="c_ptr_27_null_local_copy")
        type(c_ptr), value :: p
        if (.not. c_associated(p)) error stop 10
        p = c_null_ptr
        if (c_associated(p)) error stop 11
    end subroutine

    ! Direct reassignment, read-back, and forwarding of a bind(c) VALUE c_ptr.
    subroutine assign_bindc(q) bind(c)
        type(c_ptr), value :: q
        integer(c_int), pointer :: ip
        if (.not. c_associated(q, c_loc(t1))) error stop 12
        q = c_loc(t2)
        if (.not. c_associated(q, c_loc(t2))) error stop 13
        call c_f_pointer(q, ip)
        if (ip /= 20_c_int) error stop 14
        call read_in(q, 20_c_int)
        call read_value(q, 20_c_int)
        call read_bindc_value(q, 20_c_int)
        call read_bindc_in(q, 20_c_int)
        q = c_null_ptr
        if (c_associated(q)) error stop 15
    end subroutine

    ! Pass a bind(c) VALUE c_ptr dummy on to dummies that define it.
    subroutine fwd_unspec_bindc(q) bind(c)
        type(c_ptr), value :: q
        call set_unspec(q)
        if (.not. c_associated(q, c_loc(t2))) error stop 20
    end subroutine

    subroutine fwd_inout_bindc(q) bind(c)
        type(c_ptr), value :: q
        call set_inout(q)
        if (.not. c_associated(q, c_loc(t2))) error stop 21
    end subroutine

    subroutine fwd_out_bindc(q) bind(c)
        type(c_ptr), value :: q
        call set_out(q)
        if (.not. c_associated(q, c_loc(t2))) error stop 22
    end subroutine

    subroutine fwd_bindc_inout(q) bind(c)
        type(c_ptr), value :: q
        call set_bindc_inout(q)
        if (.not. c_associated(q, c_loc(t2))) error stop 23
    end subroutine

    subroutine fwd_bindc_out(q) bind(c)
        type(c_ptr), value :: q
        call set_bindc_out(q)
        if (.not. c_associated(q, c_loc(t2))) error stop 24
    end subroutine

    ! Pass a bind(c) intent(in), value c_ptr dummy on to readers.
    subroutine fwd_read_bindc(q) bind(c)
        type(c_ptr), intent(in), value :: q
        integer(c_int), pointer :: ip, ia(:)
        if (.not. c_associated(q, c_loc(t1))) error stop 25
        call c_f_pointer(q, ip)
        if (ip /= 10_c_int) error stop 26
        call c_f_pointer(q, ia, [1])
        if (ia(1) /= 10_c_int) error stop 27
        call read_in(q, 10_c_int)
        call read_value(q, 10_c_int)
        call read_bindc_value(q, 10_c_int)
        call read_bindc_in(q, 10_c_int)
    end subroutine

    ! Direct reassignment of a bind(c) VALUE c_funptr dummy.
    subroutine assign_funptr_bindc(fp) bind(c)
        type(c_funptr), value :: fp
        procedure(int_fn_iface), pointer :: pfn
        if (.not. c_associated(fp, c_funloc(fn1))) error stop 30
        call c_f_procpointer(fp, pfn)
        if (pfn() /= 1_c_int) error stop 31
        fp = c_funloc(fn2)
        if (.not. c_associated(fp, c_funloc(fn2))) error stop 32
        call c_f_procpointer(fp, pfn)
        if (pfn() /= 2_c_int) error stop 33
        fp = c_null_funptr
        if (c_associated(fp)) error stop 34
    end subroutine
end module

program c_ptr_27
    use iso_c_binding, only: c_ptr, c_funptr, c_loc, c_funloc, &
        c_associated, c_double
    use c_ptr_27_mod
    implicit none
    real(c_double), target :: buf(2)
    type(c_ptr) :: q, x
    type(c_funptr) :: fp

    buf = [1.0_c_double, 2.0_c_double]
    q = c_loc(buf)
    call null_local_copy(q)
    if (.not. c_associated(q, c_loc(buf))) error stop 40
    if (any(buf /= [1.0_c_double, 2.0_c_double])) error stop 41

    x = c_loc(t1)
    call assign_bindc(x)
    call fwd_unspec_bindc(x)
    call fwd_inout_bindc(x)
    call fwd_out_bindc(x)
    call fwd_bindc_inout(x)
    call fwd_bindc_out(x)
    call fwd_read_bindc(x)
    if (.not. c_associated(x, c_loc(t1))) error stop 42
    if (t1 /= 10_c_int .or. t2 /= 20_c_int) error stop 43

    fp = c_funloc(fn1)
    call assign_funptr_bindc(fp)
    if (.not. c_associated(fp, c_funloc(fn1))) error stop 44

    print *, "ok"
end program
