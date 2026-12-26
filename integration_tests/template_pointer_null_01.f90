module template_pointer_null_01_m
    implicit none

    type :: Point
        integer :: x = 0
        integer :: y = 0
    end type Point

    template ptr_tmpl {T}
        deferred type :: T
    contains
        logical function check_null()
            type(T), pointer :: p
            p => null()
            check_null = .not. associated(p)
        end function
    end template

end module template_pointer_null_01_m

program template_pointer_null_01
    use template_pointer_null_01_m
    implicit none
    instantiate ptr_tmpl {integer}, only: check_i => check_null
    instantiate ptr_tmpl {Point}, only: check_p => check_null

    if (.not. check_i()) error stop 1
    if (.not. check_p()) error stop 2
end program template_pointer_null_01
