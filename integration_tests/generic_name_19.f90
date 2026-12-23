! Where a procedure is needed (an actual argument, a procedure pointer target,
! the interface of a procedure declaration statement), the name of a generic
! interface designates its specific procedure of the same name.
module generic_name_19_m
    implicit none
    private
    public :: step, twice, scale3, apply, apply_sub, inside, hidden, host
    public :: fun_i, holder
    abstract interface
        integer function fun_i(x)
            integer, intent(in) :: x
        end function
    end interface
    interface step
        module procedure step, step_8
    end interface
    interface twice
        module procedure twice_r, twice
    end interface
    interface scale3
        integer function scale3(x)
            integer, intent(in) :: x
        end function
        real function scale3_r(x)
            real, intent(in) :: x
        end function
    end interface
    type :: holder
        procedure(twice), pointer, nopass :: f => twice
    end type
contains
    subroutine step(n, i, j)
        integer, intent(in) :: n, i
        integer, intent(out) :: j
        j = n*i + 1
    end subroutine
    subroutine step_8(n, i, j)
        integer, intent(in) :: n
        integer(8), intent(in) :: i
        integer(8), intent(out) :: j
        j = n*i + 2
    end subroutine
    integer function twice(x)
        integer, intent(in) :: x
        twice = 2*x
    end function
    real function twice_r(x)
        real, intent(in) :: x
        twice_r = 2*x
    end function
    subroutine apply(f, x, y)
        procedure(fun_i) :: f
        integer, intent(in) :: x
        integer, intent(out) :: y
        y = f(x)
    end subroutine
    subroutine apply_sub(sub, y)
        interface
            subroutine sub(n, i, j)
                integer, intent(in) :: n, i
                integer, intent(out) :: j
            end subroutine
        end interface
        integer, intent(out) :: y
        call sub(10, 4, y)
    end subroutine
    subroutine inside(y, z)
        integer, intent(out) :: y, z
        call apply(twice, 21, y)
        call apply_sub(step, z)
    end subroutine
    ! The internal procedure hides the generic interface of the module
    subroutine hidden(y)
        integer, intent(out) :: y
        call apply(twice, 5, y)
    contains
        integer function twice(x)
            integer, intent(in) :: x
            twice = x + 100
        end function
    end subroutine
    subroutine host(y)
        integer, intent(out) :: y
        call internal()
    contains
        subroutine internal()
            call apply(twice, 5, y)
        end subroutine
    end subroutine
end module

module generic_name_19_n
    use generic_name_19_m, only: double => twice, step
    implicit none
    interface step
        module procedure step_l
    end interface
contains
    subroutine step_l(l)
        logical, intent(out) :: l
        l = .true.
    end subroutine
end module

program generic_name_19
    use generic_name_19_m, only: apply, apply_sub, inside, hidden, host, &
        twice, scale3, fun_i, holder
    use generic_name_19_n, only: double, step
    implicit none
    procedure(fun_i), pointer :: p
    procedure(twice), pointer :: q
    type(holder) :: h
    integer :: y, z
    integer(8) :: z8
    logical :: l
    call inside(y, z)
    if (y /= 42 .or. z /= 41) error stop 1
    call apply(twice, 5, y)
    if (y /= 10) error stop 2
    call apply(double, 6, y)
    if (y /= 12) error stop 3
    call apply_sub(step, y)
    if (y /= 41) error stop 4
    call apply(scale3, 7, y)
    if (y /= 21) error stop 5
    call hidden(y)
    if (y /= 105) error stop 6
    call host(y)
    if (y /= 10) error stop 7

    p => twice
    if (p(7) /= 14) error stop 8
    if (.not. associated(p, twice)) error stop 9
    q => double
    if (q(8) /= 16) error stop 10
    if (h%f(9) /= 18) error stop 11
    h = holder(scale3)
    if (h%f(10) /= 30) error stop 12
    h%f => twice
    if (h%f(11) /= 22) error stop 13

    ! A reference still selects the specific procedure by its arguments
    call step(2, 3_8, z8)
    if (z8 /= 8) error stop 14
    l = .false.
    call step(l)
    if (.not. l) error stop 15
    if (abs(twice(1.5) - 3.0) > 1e-6) error stop 16
    if (abs(scale3(1.5) - 4.5) > 1e-6) error stop 17
    print *, "ok"
end program

integer function scale3(x)
    integer, intent(in) :: x
    scale3 = 3*x
end function

real function scale3_r(x)
    real, intent(in) :: x
    scale3_r = 3*x
end function
