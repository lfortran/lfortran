module template_struct_ctor_import_01_m1
    use template_struct_ctor_import_01_m0, only: d0
    implicit none

    type :: d1
        integer :: x
    end type

    template tmpl {T}
        deferred type :: T
        type(d1), parameter :: c1 = d1(42)
        type(d0), parameter :: c0 = d0(7)
        type :: holder
            type(d1) :: c = d1(11)
            type(d0) :: d = d0(13)
            type(T) :: v
        end type
    contains
        integer function take_d1(s) result(r)
            type(d1), intent(in) :: s
            r = s%x
        end function

        integer function take_d0(s) result(r)
            type(d0), intent(in) :: s
            r = s%a
        end function

        integer function make_d1_runtime(v, n) result(r)
            type(T), intent(in) :: v
            integer, intent(in) :: n
            type(d1) :: s
            s = d1(n)
            r = s%x
        end function

        integer function make_d0_runtime(v, n) result(r)
            type(T), intent(in) :: v
            integer, intent(in) :: n
            type(d0) :: s
            s = d0(n)
            r = s%a
        end function

        integer function direct_ctor(v, n) result(r)
            type(T), intent(in) :: v
            integer, intent(in) :: n
            r = take_d1(d1(n)) + take_d0(d0(n + 1)) + take_d1(d1(10)) + take_d0(d0(20))
        end function

        integer function use_params(v, n) result(r)
            type(T), intent(in) :: v
            integer, intent(in) :: n
            type(d1), parameter :: lp1 = d1(10)
            type(d0), parameter :: lp0 = d0(5)
            r = c1%x + c0%a + lp1%x + lp0%a + n
        end function
    end template
end module
