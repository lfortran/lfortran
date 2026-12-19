subroutine check_shadow(npoles, res)
    implicit none
    type params_t
        integer :: npoles(2)
    end type params_t
    integer, intent(in) :: npoles
    integer, intent(out) :: res
    type(params_t) :: pars

    pars%npoles(1) = npoles
    pars%npoles(2) = npoles * 2
    res = pars%npoles(1) + pars%npoles(2)
end subroutine

program derived_types_member_shadow_arg_01
    implicit none
    integer :: res

    call check_shadow(7, res)
    if (res /= 21) error stop 1
    print *, "ok"
end program
