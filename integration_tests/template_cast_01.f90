module template_cast_01_m
    implicit none

    template cast_tmpl {T}
        deferred type :: T
    contains
        integer function to_int(x, marker)
            real, intent(in) :: x
            type(T), intent(in) :: marker
            to_int = x
        end function

        integer(8) function widen_int(x, marker)
            integer(4), intent(in) :: x
            type(T), intent(in) :: marker
            widen_int = x
        end function

        real(8) function widen_real(x, marker)
            real(4), intent(in) :: x
            type(T), intent(in) :: marker
            widen_real = x
        end function

        real function to_real(x, marker)
            integer, intent(in) :: x
            type(T), intent(in) :: marker
            to_real = x
        end function
    end template

end module template_cast_01_m

program template_cast_01
    use template_cast_01_m
    implicit none
    instantiate cast_tmpl {integer}, only: &
        to_int_i => to_int, widen_int_i => widen_int, &
        widen_real_i => widen_real, to_real_i => to_real

    if (to_int_i(3.7, 0) /= 3) error stop 1
    if (to_int_i(-2.9, 0) /= -2) error stop 2
    if (widen_int_i(42, 0) /= 42_8) error stop 3
    if (abs(widen_real_i(1.5, 0) - 1.5_8) > 1.0e-6_8) error stop 4
    if (abs(to_real_i(7, 0) - 7.0) > 1.0e-6) error stop 5
end program template_cast_01
