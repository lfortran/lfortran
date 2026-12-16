module nested_vars_37_mod
    implicit none
    integer :: npol = 2
    integer :: nbgrp = 3
contains
    subroutine fill_1d(a, val)
        integer, intent(inout) :: a(:)
        integer, intent(in) :: val
        a = val
    end subroutine

    subroutine scale_2d(x, factor)
        real, intent(inout) :: x(:,:)
        real, intent(in) :: factor
        x = x * factor
    end subroutine
end module

module nested_vars_37_host_mod
    implicit none
contains
    subroutine mod_host_sub(ldap, mps, psip)
        use nested_vars_37_mod, only: npol, scale_2d
        implicit none
        integer, intent(in) :: ldap, mps
        real, intent(inout) :: psip(npol*ldap, mps)
        call inner_mod()
    contains
        subroutine inner_mod()
            psip = 2.0
            call scale_2d(psip, 3.0)
        end subroutine
    end subroutine
end module

subroutine ext_host_dummy(ldap, mps, psip, total)
    use nested_vars_37_mod, only: npol, scale_2d
    implicit none
    integer, intent(in) :: ldap, mps
    real, intent(inout) :: psip(npol*ldap, mps)
    real, intent(out) :: total
    call inner_dummy()
    total = inner_sum()
contains
    subroutine inner_dummy()
        psip = 1.5
        call scale_2d(psip, 2.0)
    end subroutine

    real function inner_sum()
        inner_sum = sum(psip + 1.0)
    end function
end subroutine

subroutine ext_host_local(flag)
    use nested_vars_37_mod, only: nbgrp, fill_1d
    implicit none
    logical, intent(in) :: flag
    integer :: recv_counts(nbgrp)
    recv_counts = 0
    call inner_local()
    if (any(recv_counts /= 42)) error stop 1
contains
    subroutine inner_local()
        if (flag .and. nbgrp > 1) then
            call fill_1d(recv_counts, 42)
        end if
    end subroutine
end subroutine

program nested_vars_37
    use nested_vars_37_host_mod, only: mod_host_sub
    implicit none
    interface
        subroutine ext_host_dummy(ldap, mps, psip, total)
            integer, intent(in) :: ldap, mps
            real, intent(inout) :: psip(2*ldap, mps)
            real, intent(out) :: total
        end subroutine
        subroutine ext_host_local(flag)
            logical, intent(in) :: flag
        end subroutine
    end interface

    real :: psip(4, 2)
    real :: total

    call ext_host_dummy(2, 2, psip, total)
    if (any(abs(psip - 3.0) > 1e-6)) error stop 2
    if (abs(total - 32.0) > 1e-6) error stop 3

    call ext_host_local(.true.)

    call mod_host_sub(2, 2, psip)
    if (any(abs(psip - 6.0) > 1e-6)) error stop 4

    print *, "ok"
end program
