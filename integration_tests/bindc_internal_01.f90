! Internal procedures with BIND(C) have no binding label: equal names in
! different hosts, or as an external procedure, are different procedures.
module bindc_internal_01_mod
    use iso_c_binding
    implicit none
    interface
        subroutine qsort(base, n, width, compare) bind(c)
            import :: c_ptr, c_size_t, c_funptr
            type(c_ptr), value :: base
            integer(c_size_t), value :: n, width
            type(c_funptr), value :: compare
        end subroutine
    end interface
contains
    integer function sort_up(a) result(calls)
        integer(c_int), target, intent(inout) :: a(:)
        calls = 0
        call qsort(c_loc(a), size(a, kind=c_size_t), 4_c_size_t, &
            c_funloc(order))
    contains
        integer(c_int) function order(p, q) bind(c)
            integer(c_int), intent(in) :: p, q
            calls = calls + 1
            order = p - q
        end function
    end function

    integer function sort_down(a) result(calls)
        integer(c_int), target, intent(inout) :: a(:)
        real :: scale
        calls = 0
        scale = -1
        call qsort(c_loc(a), size(a, kind=c_size_t), 4_c_size_t, &
            c_funloc(order))
    contains
        integer(c_int) function order(p, q) bind(c)
            integer(c_int), intent(in) :: p, q
            calls = calls + 1
            order = int(scale)*(p - q)
        end function
    end function

    ! A module procedure keeps its binding label
    integer(c_int) function labeled(k) bind(c)
        integer(c_int), value :: k
        labeled = 5*k
    end function
end module

subroutine external_host(r)
    use iso_c_binding, only: c_int
    implicit none
    integer(c_int), intent(out) :: r
    r = level(2)
contains
    integer(c_int) function level(k) bind(c)
        integer(c_int), intent(in) :: k
        level = 100*k
    end function
end subroutine

program bindc_internal_01
    use bindc_internal_01_mod, only: sort_up, sort_down
    use iso_c_binding
    implicit none
    interface
        subroutine external_host(r)
            import :: c_int
            integer(c_int), intent(out) :: r
        end subroutine
        integer(c_int) function by_label(k) bind(c, name="labeled")
            import :: c_int
            integer(c_int), value :: k
        end function
    end interface
    integer(c_int), target :: a(6) = [3, 1, 6, 2, 5, 4]
    integer(c_int) :: r

    if (sort_up(a) < 5) error stop 1
    if (any(a /= [1, 2, 3, 4, 5, 6])) error stop 2
    if (sort_down(a) < 5) error stop 3
    if (any(a /= [6, 5, 4, 3, 2, 1])) error stop 4
    if (level(2) /= 2000) error stop 5
    call external_host(r)
    if (r /= 200) error stop 6
    if (by_label(3) /= 15) error stop 7
    print *, "ok"
contains
    integer(c_int) function level(k) bind(c)
        integer(c_int), intent(in) :: k
        level = 1000*k
    end function
end program

integer function level(k)
    implicit none
    integer, intent(in) :: k
    level = 3*k
end function
