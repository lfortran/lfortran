module template_module_helper_01_m
    implicit none
    private
    public :: helper_tmpl

    template helper_tmpl {T}
        deferred type :: T
    contains
        integer function next_id(x) result(r)
            type(T), intent(in) :: x
            call bump_sub()
            r = bump_fn()
        end function
    end template

contains

    subroutine bump_sub()
        integer, save :: count = 0
        count = count + 1
    end subroutine bump_sub

    integer function bump_fn()
        integer, save :: id = 0
        id = id + 1
        bump_fn = id
    end function bump_fn

end module template_module_helper_01_m

program template_module_helper_01
    use template_module_helper_01_m, only: helper_tmpl
    implicit none
    instantiate helper_tmpl {integer}, only: next_id_i => next_id
    instantiate helper_tmpl {real}, only: next_id_r => next_id

    if (next_id_i(0) /= 1) error stop 1
    if (next_id_r(0.0) /= 2) error stop 2
    if (next_id_i(0) /= 3) error stop 3
end program template_module_helper_01
