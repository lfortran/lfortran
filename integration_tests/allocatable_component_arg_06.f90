module allocatable_component_arg_06_mod
    implicit none
    type :: t
        real, allocatable :: r
        real(8), allocatable :: d
        integer, allocatable :: i
        complex, allocatable :: z
        logical, allocatable :: l
    end type
    type :: wrap_t
        type(t) :: y
    end type
contains
    subroutine set_real(v)
        real, intent(out) :: v
        v = 4.5
    end subroutine

    subroutine add_real(v)
        real, intent(inout) :: v
        v = v + 3.5
    end subroutine

    subroutine set_dble(v)
        real(8), intent(out) :: v
        v = 2.25d0
    end subroutine

    subroutine set_int(v)
        integer, intent(out) :: v
        v = 42
    end subroutine

    subroutine add_int(v)
        integer, intent(inout) :: v
        v = v + 1
    end subroutine

    subroutine set_cplx(v)
        complex, intent(out) :: v
        v = (1.0, -2.0)
    end subroutine

    subroutine set_log(v)
        logical, intent(out) :: v
        v = .true.
    end subroutine

    subroutine add_real_target(v)
        real, intent(inout), target :: v
        v = v * 2.0
    end subroutine

    subroutine read_real(v, expected)
        real, intent(in) :: v
        real, intent(in) :: expected
        if (v /= expected) error stop
    end subroutine

    integer function bump(v) result(old)
        integer, intent(inout) :: v
        old = v
        v = v + 10
    end function
end module

program allocatable_component_arg_06
    use allocatable_component_arg_06_mod
    implicit none
    interface
        subroutine ext_set(v)
            real, intent(out) :: v
        end subroutine
    end interface
    type(t) :: x
    type(t) :: arr(2)
    type(wrap_t) :: w
    integer :: old

    allocate(x%r, x%d, x%i, x%z, x%l)
    x%r = 1.0
    x%d = 1.0d0
    x%i = 1
    x%z = (0.0, 0.0)
    x%l = .false.

    call set_real(x%r)
    if (x%r /= 4.5) error stop
    call add_real(x%r)
    if (x%r /= 8.0) error stop
    call read_real(x%r, 8.0)
    call add_real_target(x%r)
    if (x%r /= 16.0) error stop
    call set_dble(x%d)
    if (x%d /= 2.25d0) error stop
    call set_int(x%i)
    if (x%i /= 42) error stop
    call add_int(x%i)
    if (x%i /= 43) error stop
    old = bump(x%i)
    if (old /= 43) error stop
    if (x%i /= 53) error stop
    call set_cplx(x%z)
    if (x%z /= (1.0, -2.0)) error stop
    call set_log(x%l)
    if (x%l .neqv. .true.) error stop
    call ext_set(x%r)
    if (x%r /= 7.25) error stop

    allocate(arr(2)%r)
    arr(2)%r = 1.0
    call set_real(arr(2)%r)
    if (arr(2)%r /= 4.5) error stop
    call add_real(arr(2)%r)
    if (arr(2)%r /= 8.0) error stop

    allocate(w%y%i)
    w%y%i = 5
    call add_int(w%y%i)
    if (w%y%i /= 6) error stop
    call set_int(w%y%i)
    if (w%y%i /= 42) error stop

    print *, "PASS"
end program

subroutine ext_set(v)
    real, intent(out) :: v
    v = 7.25
end subroutine
