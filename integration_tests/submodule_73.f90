module submodule_73_mod
    implicit none
    integer :: mod_val = 10
    type :: pair_t
        integer :: a
        integer :: b
    end type
    interface
        module integer function get_val(x)
            integer, intent(in) :: x
        end function
        module subroutine add_val(x)
            integer, intent(in) :: x
        end subroutine
        module subroutine noop()
        end subroutine
        module function sum_arr(arr) result(res)
            integer, intent(in) :: arr(:)
            integer :: res
        end function
        module function make_pair(a, b) result(p)
            integer, intent(in) :: a, b
            type(pair_t) :: p
        end function
        module integer function scale_i(x)
            integer, intent(in) :: x
        end function
        module real function scale_r(x)
            real, intent(in) :: x
        end function
        module integer function get_from_sub2(x)
            integer, intent(in) :: x
        end function
    end interface
    interface scale_val
        module procedure scale_i, scale_r
    end interface
contains
    integer function call_from_parent(x)
        integer, intent(in) :: x
        call_from_parent = scale_i(x) + 1
    end function
end module

submodule (submodule_73_mod) submodule_73_sub1
    implicit none
    integer :: sub1_val = 20
    interface
        module integer function sub2_add(x)
            integer, intent(in) :: x
        end function
    end interface
contains
    integer function sub1_helper(x)
        integer, intent(in) :: x
        sub1_helper = x + sub1_val
    end function

    module procedure get_val
        get_val = sub1_helper(x) + mod_val
    end procedure

    module subroutine add_val(x)
        integer, intent(in) :: x
        mod_val = mod_val + x
    end subroutine

    module subroutine noop()
    end subroutine

    module function sum_arr(arr) result(res)
        integer, intent(in) :: arr(:)
        integer :: res
        integer :: i
        res = 0
        do i = 1, size(arr)
            res = res + arr(i)
        end do
    end function

    module function make_pair(a, b) result(p)
        integer, intent(in) :: a, b
        type(pair_t) :: p
        p%a = a
        p%b = b
    end function

    module integer function scale_i(x)
        integer, intent(in) :: x
        scale_i = x * 10
    end function

    module real function scale_r(x)
        real, intent(in) :: x
        scale_r = x * 2.0
    end function

    module integer function get_from_sub2(x)
        integer, intent(in) :: x
        get_from_sub2 = sub2_add(x)
    end function
end submodule

submodule (submodule_73_mod:submodule_73_sub1) submodule_73_sub2
    implicit none
    integer :: sub2_val = 30
contains
    module integer function sub2_add(x)
        integer, intent(in) :: x
        sub2_add = get_val(x) + sub2_val
    end function
end submodule

program submodule_73
    use submodule_73_mod
    implicit none
    integer :: a(3)
    type(pair_t) :: p

    call noop()
    call add_val(5)
    if (get_val(1) /= 36) error stop

    a = [2, 4, 6]
    if (sum_arr(a) /= 12) error stop

    p = make_pair(3, 7)
    if (p%a /= 3 .or. p%b /= 7) error stop

    if (scale_val(4) /= 40) error stop
    if (abs(scale_val(2.5) - 5.0) > 1.0e-6) error stop
    if (call_from_parent(4) /= 41) error stop

    if (get_from_sub2(2) /= 67) error stop
    print *, "ok"
end program
