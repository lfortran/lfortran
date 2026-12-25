! External bind(c) procedures; c_ptr_bindc_dummy_02.f90 has their interfaces
subroutine f_in(p, r) bind(c)
    use iso_c_binding, only: c_ptr, c_int, c_f_pointer
    implicit none
    type(c_ptr), intent(in) :: p
    integer(c_int), intent(out) :: r
    integer(c_int), pointer :: i
    call c_f_pointer(p, i)
    r = i
end subroutine

subroutine f_out(p, q) bind(c)
    use iso_c_binding, only: c_ptr
    implicit none
    type(c_ptr), intent(out) :: p
    type(c_ptr), value :: q
    p = q
end subroutine

subroutine f_swap(p, q) bind(c)
    use iso_c_binding, only: c_ptr
    implicit none
    type(c_ptr), intent(inout) :: p, q
    type(c_ptr) :: t
    t = p
    p = q
    q = t
end subroutine

subroutine f_optional(p, q, r) bind(c)
    use iso_c_binding, only: c_ptr, c_int, c_f_pointer, c_associated
    implicit none
    type(c_ptr), intent(in), optional :: p, q
    integer(c_int), intent(out) :: r
    integer(c_int), pointer :: i
    r = 0
    if (present(p)) then
        call c_f_pointer(p, i)
        r = i
    end if
    if (present(q)) then
        r = r + 1000
        if (c_associated(q)) r = r + 1000
    end if
end subroutine

subroutine f_array(n, a, r) bind(c)
    use iso_c_binding, only: c_ptr, c_int, c_f_pointer
    implicit none
    integer(c_int), value :: n
    type(c_ptr), intent(in) :: a(n)
    integer(c_int), intent(out) :: r
    integer(c_int), pointer :: i
    integer :: k
    r = 0
    do k = 1, n
        call c_f_pointer(a(k), i)
        r = 10*r + i
    end do
end subroutine

subroutine f_apply(f, p, r) bind(c)
    use iso_c_binding, only: c_ptr, c_funptr, c_int, c_f_procpointer
    implicit none
    type(c_funptr), intent(in) :: f
    type(c_ptr), intent(in) :: p
    integer(c_int), intent(out) :: r
    abstract interface
        subroutine callback(p, r) bind(c)
            import :: c_ptr, c_int
            type(c_ptr), intent(in) :: p
            integer(c_int), intent(out) :: r
        end subroutine
    end interface
    procedure(callback), pointer :: g
    call c_f_procpointer(f, g)
    call g(p, r)
end subroutine
