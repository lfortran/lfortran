! ASSOCIATE names, pointers and allocatables of type(c_ptr) and type(c_funptr)
! passed to VALUE dummies of bind(c) procedures
module c_ptr_bindc_value_01_m
    use iso_c_binding
    implicit none
contains
    integer(c_int) function item(p) bind(c) result(r)
        type(c_ptr), value :: p
        integer(c_int), pointer :: i
        r = -1
        if (.not. c_associated(p)) return
        call c_f_pointer(p, i)
        r = i
    end function

    integer(c_int) function two(p, n, q) bind(c) result(r)
        type(c_ptr), value :: p, q
        integer(c_int), value :: n
        r = item(p) + n*item(q)
    end function

    integer(c_int) function seven() bind(c) result(r)
        r = 7
    end function

    integer(c_int) function call_it(f) bind(c) result(r)
        type(c_funptr), value :: f
        procedure(seven), pointer :: g
        r = -1
        if (.not. c_associated(f)) return
        call c_f_procpointer(f, g)
        r = g()
    end function

    integer function from_dummies(p, a, v) result(r)
        type(c_ptr), pointer, intent(in) :: p
        type(c_ptr), allocatable, intent(in) :: a
        type(c_ptr), target, intent(in) :: v
        r = item(p) + 10*item(a)
        associate (z => v)
            r = r + 100*item(z)
        end associate
    end function
end module

program c_ptr_bindc_value_01
    use c_ptr_bindc_value_01_m
    implicit none
    type t
        type(c_ptr) :: p
    end type
    integer(c_int), target :: n(3) = [4, 5, 6]
    type(c_ptr), target :: v, w(2)
    type(c_ptr), pointer :: q
    type(c_ptr), allocatable :: a
    type(c_funptr), target :: f
    type(c_funptr), pointer :: g
    type(c_funptr), allocatable :: h
    type(t) :: d

    v = c_loc(n(1))
    w = [c_loc(n(2)), c_loc(n(3))]
    d%p = c_loc(n(2))
    q => v
    allocate(a)
    a = c_loc(n(3))

    if (item(q) /= 4 .or. item(a) /= 6) error stop 1
    if (two(q, 10_c_int, a) /= 64 .or. two(a, 10_c_int, v) /= 46) error stop 2
    associate (x => v, y => w(2), z => d%p, e => c_loc(n(3)))
        if (item(x) /= 4) error stop 3
        if (item(y) /= 6) error stop 4
        if (item(z) /= 5) error stop 5
        if (item(e) /= 6) error stop 6
        if (two(y, 10_c_int, x) /= 46) error stop 7
    end associate
    q => w(1)
    if (item(q) /= 5) error stop 8
    if (from_dummies(q, a, v) /= 465) error stop 9

    ! The dummy is a copy of the null pointer, not the address of the variable
    v = c_null_ptr
    a = c_null_ptr
    q => v
    if (item(q) /= -1 .or. item(a) /= -1) error stop 10
    associate (x => v)
        if (item(x) /= -1) error stop 11
    end associate

    f = c_funloc(seven)
    g => f
    allocate(h)
    h = f
    if (call_it(g) /= 7 .or. call_it(h) /= 7) error stop 12
    associate (x => f)
        if (call_it(x) /= 7) error stop 13
    end associate
    f = c_null_funptr
    if (call_it(g) /= -1) error stop 14
    deallocate(a, h)
    print *, "ok"
end program
