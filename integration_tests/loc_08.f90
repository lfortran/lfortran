module loc_08_mod
    use iso_c_binding, only: c_loc, c_associated, c_f_pointer, c_int
    implicit none

    type :: loc_08_t
        integer :: a = 0
        real(8) :: b = 0
    end type

    type :: loc_08_holder
        integer :: n = 0
        integer, allocatable :: as
        type(loc_08_t), allocatable :: ts
    end type

    integer, allocatable, target :: loc_08_modvar
contains
    ! the address of the actual argument, taken through a plain dummy
    integer(8) function addr_i(d)
        integer, intent(in) :: d
        addr_i = loc(d)
    end function

    integer(8) function addr_r(d)
        real(8), intent(in) :: d
        addr_r = loc(d)
    end function

    integer(8) function addr_z(d)
        complex, intent(in) :: d
        addr_z = loc(d)
    end function

    integer(8) function addr_l(d)
        logical, intent(in) :: d
        addr_l = loc(d)
    end function

    integer(8) function addr_t(d)
        type(loc_08_t), intent(in) :: d
        addr_t = loc(d)
    end function

    integer(8) function addr_c(d)
        character(len=*), intent(in) :: d
        addr_c = loc(d)
    end function

    ! an allocatable scalar dummy
    subroutine alloc_dummy(d)
        integer, allocatable, intent(in) :: d
        if (loc(d) /= addr_i(d)) error stop 31
    end subroutine

    subroutine alloc_dummy_t(d)
        type(loc_08_t), allocatable, intent(in) :: d
        if (loc(d) /= addr_t(d)) error stop 32
        if (loc(d) /= loc(d%a)) error stop 33
    end subroutine
end module

program loc_08
    use loc_08_mod
    implicit none
    integer, allocatable, target :: as
    real(8), allocatable :: rs
    complex, allocatable :: zs
    logical, allocatable :: ls
    type(loc_08_t), allocatable, target :: ts
    character(len=:), allocatable :: cs
    type(loc_08_holder) :: o
    integer, allocatable :: un
    integer, pointer :: p
    type(loc_08_t), pointer :: pt
    integer(c_int), allocatable, target :: ci
    integer(c_int), pointer :: q

    allocate(as, rs, zs, ls, ts)
    as = 5
    rs = 1
    zs = (1.0, 2.0)
    ls = .true.
    cs = "hello"
    allocate(o%as, o%ts)
    o%as = 1
    allocate(loc_08_modvar)
    loc_08_modvar = 2

    ! loc of an allocatable scalar is the address of its data
    if (loc(as) /= addr_i(as)) error stop 1
    p => as
    if (loc(as) /= loc(p)) error stop 2
    if (loc(rs) /= addr_r(rs)) error stop 3
    if (loc(zs) /= addr_z(zs)) error stop 4
    if (loc(ls) /= addr_l(ls)) error stop 5
    if (loc(ts) /= addr_t(ts)) error stop 6
    if (loc(ts) /= loc(ts%a)) error stop 7
    pt => ts
    if (loc(ts) /= loc(pt)) error stop 8
    if (loc(cs) /= addr_c(cs)) error stop 9

    ! an allocatable scalar component
    if (loc(o%as) /= addr_i(o%as)) error stop 10
    if (loc(o%ts) /= addr_t(o%ts)) error stop 11
    if (loc(o%ts) /= loc(o%ts%a)) error stop 12

    ! a dummy and a module variable
    call alloc_dummy(as)
    call alloc_dummy_t(ts)
    if (loc(loc_08_modvar) /= addr_i(loc_08_modvar)) error stop 13

    ! not allocated: no data
    if (loc(un) /= 0) error stop 14

    ! c_loc of an allocatable scalar
    if (.not. c_associated(c_loc(as), c_loc(p))) error stop 15
    if (transfer(c_loc(as), 0_8) /= addr_i(as)) error stop 16
    allocate(ci)
    ci = 0
    call c_f_pointer(c_loc(ci), q)
    q = 7
    if (ci /= 7) error stop 17
    if (transfer(c_loc(ts), 0_8) /= addr_t(ts)) error stop 18
    if (transfer(c_loc(loc_08_modvar), 0_8) /= addr_i(loc_08_modvar)) error stop 19

    print *, "OK"
end program
