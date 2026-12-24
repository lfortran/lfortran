! type(c_ptr) and type(c_funptr) dummies of bind(c) procedures in other files,
! called from Fortran through interfaces and from C.
module c_ptr_bindc_dummy_02_m
    use iso_c_binding
    implicit none
    interface
        subroutine f_in(p, r) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), intent(in) :: p
            integer(c_int), intent(out) :: r
        end subroutine
        subroutine c_in(p, r) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), intent(in) :: p
            integer(c_int), intent(out) :: r
        end subroutine
        subroutine f_out(p, q) bind(c)
            import :: c_ptr
            type(c_ptr), intent(out) :: p
            type(c_ptr), value :: q
        end subroutine
        subroutine f_swap(p, q) bind(c)
            import :: c_ptr
            type(c_ptr), intent(inout) :: p, q
        end subroutine
        subroutine f_optional(p, q, r) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), intent(in), optional :: p, q
            integer(c_int), intent(out) :: r
        end subroutine
        subroutine c_optional(p, q, r) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), intent(in), optional :: p, q
            integer(c_int), intent(out) :: r
        end subroutine
        subroutine f_array(n, a, r) bind(c)
            import :: c_ptr, c_int
            integer(c_int), value :: n
            type(c_ptr), intent(in) :: a(n)
            integer(c_int), intent(out) :: r
        end subroutine
        subroutine f_apply(f, p, r) bind(c)
            import :: c_ptr, c_funptr, c_int
            type(c_funptr), intent(in) :: f
            type(c_ptr), intent(in) :: p
            integer(c_int), intent(out) :: r
        end subroutine
        subroutine c_apply(f, p, r) bind(c)
            import :: c_ptr, c_funptr, c_int
            type(c_funptr), intent(in) :: f
            type(c_ptr), intent(in) :: p
            integer(c_int), intent(out) :: r
        end subroutine
        integer(c_int) function c_check() bind(c)
            import :: c_int
        end function
    end interface
contains
    ! A callback
    subroutine twice(p, r) bind(c)
        type(c_ptr), intent(in) :: p
        integer(c_int), intent(out) :: r
        call f_in(p, r)
        r = 2*r
    end subroutine

    ! Optional dummies that are passed on, present or not
    integer function forward(p, q) result(r)
        type(c_ptr), intent(in), optional :: p, q
        integer(c_int) :: s
        call f_optional(p, q, s)
        r = s
        call c_optional(p, q, s)
        if (s /= r) error stop 1
    end function

    integer(c_int) function forward_bindc(p, q) bind(c) result(r)
        type(c_ptr), intent(in), optional :: p, q
        integer(c_int) :: s
        call f_optional(p, q, r)
        call c_optional(p, q, s)
        if (s /= r) error stop 2
    end function

    ! The same with procedures that are not bind(c) called by bind(c) ones
    integer function item(p) result(r)
        type(c_ptr), intent(in), optional :: p
        integer(c_int), pointer :: i
        r = 0
        if (.not. present(p)) return
        call c_f_pointer(p, i)
        r = i
    end function

    integer function item_target(p) result(r)
        type(c_ptr), target, intent(in), optional :: p
        r = 0
        if (present(p)) r = item(p)
    end function

    integer(c_int) function forward_in(p) bind(c) result(r)
        type(c_ptr), intent(in), optional :: p
        r = item(p) + 10*item_target(p)
    end function

    integer(c_int) function forward_target(p) bind(c) result(r)
        type(c_ptr), target, intent(in), optional :: p
        r = item(p) + 10*item_target(p)
    end function

    integer(c_int) function forward_inout(p) bind(c) result(r)
        type(c_ptr), intent(inout), optional :: p
        r = item(p) + 10*item_target(p)
    end function

    integer(c_int) function forward_unspecified(p) bind(c) result(r)
        type(c_ptr), optional :: p
        r = item(p) + 10*item_target(p)
    end function

    ! A pointer dummy is associated with the TARGET dummy
    integer function item_pointer(q) result(r)
        type(c_ptr), pointer, intent(in) :: q
        r = 0
        if (associated(q)) r = item(q)
    end function

    integer(c_int) function forward_pointer(w) bind(c) result(r)
        type(c_ptr), target, intent(in) :: w
        r = item_pointer(w)
    end function

    ! The passed value is not changed through another reference to it
    subroutine dummies(p, q, f)
        type(c_ptr), intent(inout) :: p
        type(c_ptr), value :: q
        type(c_funptr), intent(in) :: f
        integer(c_int) :: r
        call f_swap(p, q)
        call c_in(p, r)
        if (r /= 6) error stop 3
        call f_in(q, r)
        if (r /= 5) error stop 4
        call f_apply(f, q, r)
        if (r /= 10) error stop 5
        call c_apply(f, p, r)
        if (r /= 12) error stop 6
    end subroutine
end module

program c_ptr_bindc_dummy_02
    use c_ptr_bindc_dummy_02_m
    implicit none
    integer(c_int), target :: t(3) = [5, 6, 7]
    integer(c_int) :: r
    type(c_ptr) :: p, q, a(3)
    type(c_funptr) :: f
    integer :: k

    if (c_check() /= 0) error stop 10
    p = c_loc(t(1))
    call f_in(p, r)
    if (r /= 5) error stop 11
    call c_in(c_loc(t(2)), r)
    if (r /= 6) error stop 12
    call f_out(q, c_loc(t(2)))
    call f_swap(p, q)
    call f_in(p, r)
    if (r /= 6) error stop 13
    call c_in(q, r)
    if (r /= 5) error stop 14
    do k = 1, 3
        call f_out(a(k), c_loc(t(k)))
    end do
    call f_array(3_c_int, a, r)
    if (r /= 567) error stop 15
    call f_swap(a(1), a(3))
    call f_array(2_c_int, a(2:3), r)
    if (r /= 65) error stop 16

    if (forward() /= 0) error stop 21
    if (forward(p) /= 6) error stop 22
    if (forward(q=p) /= 2000) error stop 23
    if (forward(q, c_null_ptr) /= 1005) error stop 24
    if (forward_bindc() /= 0) error stop 25
    if (forward_bindc(p) /= 6) error stop 26
    if (forward_bindc(q=a(1)) /= 2000) error stop 27
    if (forward_bindc(q, c_null_ptr) /= 1005) error stop 28

    if (forward_in() /= 0 .or. forward_in(p) /= 66) error stop 41
    if (forward_target() /= 0 .or. forward_target(p) /= 66) error stop 42
    if (forward_inout() /= 0 .or. forward_inout(p) /= 66) error stop 43
    if (forward_unspecified() /= 0 .or. forward_unspecified(p) /= 66) error stop 44
    if (forward_pointer(p) /= 6) error stop 45

    f = c_funloc(twice)
    call f_apply(f, p, r)
    if (r /= 12) error stop 31
    call c_apply(c_funloc(twice), a(1), r)
    if (r /= 14) error stop 32
    call c_apply(c_funloc(f_in), a(1), r)
    if (r /= 7) error stop 33
    call dummies(q, p, f)
    call c_in(q, r)
    if (r /= 6) error stop 34
    call c_in(p, r)
    if (r /= 6) error stop 35
    print *, "ok"
end program
