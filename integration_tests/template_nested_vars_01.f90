program template_nested_vars_01
    implicit none
    integer :: acc

    template tmpl {T}
        deferred type :: T
        public :: run_sub, run_fn
    contains
        subroutine run_sub(v)
            type(T), intent(in) :: v
            call bump()
            call bump(3)
        end subroutine

        integer function run_fn(v) result(res)
            type(T), intent(in) :: v
            res = read_plus(10)
        end function
    end template

    instantiate tmpl {integer}, only: run_sub_i => run_sub, run_fn_i => run_fn
    instantiate tmpl {real}, only: run_sub_r => run_sub, run_fn_r => run_fn

    acc = 0
    call run_sub_i(1)
    if (acc /= 4) error stop
    if (run_fn_i(1) /= 14) error stop

    call run_sub_r(1.0)
    if (acc /= 8) error stop
    if (run_fn_r(1.0) /= 18) error stop
    print *, acc
contains
    subroutine bump(delta)
        integer, intent(in), optional :: delta
        if (present(delta)) then
            acc = acc + delta
        else
            acc = acc + 1
        end if
    end subroutine

    integer function read_plus(offset) result(r)
        integer, intent(in) :: offset
        r = acc + offset
    end function
end program
