! Extending a symbol that is not a derived type (variable, parameter,
! subroutine, function, generic interface — local, host-associated, or
! USE-associated) must emit a semantic error rather than crashing in ASR.
module extends_non_dt_defs
    implicit none
    integer :: mod_var
    type :: valid_base
        integer :: v
    end type
    interface mod_gen
        module procedure mod_sub
    end interface
contains
    subroutine mod_sub()
    end subroutine
    integer function mod_fun()
        mod_fun = 1
    end function
end module

module extends_non_dt_cases
    use extends_non_dt_defs
    implicit none
    integer :: host_var
    integer, parameter :: host_param = 1

    type, extends(host_var) :: t_var  ! {Error} extends requires a derived type
        integer :: a
    end type

    type, extends(host_param) :: t_param  ! {Error} extends requires a derived type
        integer :: a
    end type

    type, extends(mod_var) :: t_mod_var  ! {Error} extends requires a derived type
        integer :: a
    end type

    type, extends(mod_sub) :: t_mod_sub  ! {Error} extends requires a derived type
        integer :: a
    end type

    type, extends(mod_fun) :: t_mod_fun  ! {Error} extends requires a derived type
        integer :: a
    end type

    type, extends(mod_gen) :: t_mod_gen  ! {Error} extends requires a derived type
        integer :: a
    end type

    type, extends(host_var) :: t_pdt(k)  ! {Error} extends requires a derived type
        integer, kind :: k
        integer(k) :: a
    end type

    type, extends(valid_base) :: t_ok
        integer :: extra
    end type
contains
    subroutine contained_sub()
        type, extends(host_var) :: t_host_var  ! {Error} extends requires a derived type
            integer :: a
        end type
    end subroutine
end module
