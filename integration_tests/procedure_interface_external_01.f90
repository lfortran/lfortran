! External procedures whose interface is that of a separate module procedure.
module procedure_interface_external_01_mod
    implicit none
    interface
        module subroutine dispatch(k)
            integer, intent(inout) :: k
        end subroutine
        module function scaled(x) result(y)
            integer, intent(in) :: x(:)
            integer :: y
        end function
    end interface
end module

submodule (procedure_interface_external_01_mod) procedure_interface_external_01_sub
    implicit none
contains
    module function scaled(x) result(y)
        integer, intent(in) :: x(:)
        integer :: y
        y = -x(1)
    end function

    module subroutine dispatch(k)
        integer, intent(inout) :: k
        ! The interface is that of the procedure itself
        procedure(dispatch) :: pie01_add
        procedure(scaled) :: pie01_total
        call pie01_add(k)
        k = k + pie01_total([k, 1])
    end subroutine
end submodule

subroutine pie01_add(k)
    implicit none
    integer, intent(inout) :: k
    k = k + 41
end subroutine

function pie01_total(x) result(y)
    implicit none
    integer, intent(in) :: x(:)
    integer :: y
    y = 10*sum(x)
end function

program procedure_interface_external_01
    use procedure_interface_external_01_mod
    implicit none
    procedure(dispatch) :: pie01_add
    integer :: k
    k = 1
    call dispatch(k)
    if (k /= 472) error stop 1
    call pie01_add(k)
    if (k /= 513) error stop 2
    if (scaled([3, 4]) /= -3) error stop 3
    print *, "ok"
end program
