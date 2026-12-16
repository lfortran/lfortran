! Struct components and generic bindings keep their names under
! --all-mangling --mangle-underscore so they cannot collide with unrenamed
! type-bound specific bindings in Struct::m_symtab (#17305).
module mangle_underscore_10_m
    implicit none
    type :: mod_t
        integer :: x = 7
    contains
        procedure :: mangle_underscore_10_m_x_ => mod_get_x
        procedure :: mangle_underscore_10_m_g_ => mod_get_g
        generic :: g => mangle_underscore_10_m_g_
    end type
contains
    integer function mod_get_x(self)
        class(mod_t), intent(in) :: self
        mod_get_x = self%x + 5
    end function
    integer function mod_get_g(self)
        class(mod_t), intent(in) :: self
        mod_get_g = self%x + 10
    end function
    integer function prog_get_x()
        prog_get_x = 20
    end function
    integer function prog_get_g(k)
        integer, intent(in) :: k
        prog_get_g = k + 30
    end function
end module

program mangle_underscore_10
    use mangle_underscore_10_m, only: mod_t, prog_get_x, prog_get_g
    implicit none
    type :: prog_t
        integer :: x = 10
    contains
        procedure, nopass :: x_ => prog_get_x
        procedure, nopass :: g_ => prog_get_g
        generic :: g => g_
    end type
    type(mod_t) :: a
    type(prog_t) :: b
    if (a%x /= 7) error stop 1
    if (a%mangle_underscore_10_m_x_() /= 12) error stop 2
    if (a%g() /= 17) error stop 3
    if (a%mangle_underscore_10_m_g_() /= 17) error stop 4
    a = mod_t(11)
    if (a%x /= 11) error stop 5
    if (a%mangle_underscore_10_m_x_() /= 16) error stop 6
    if (a%g() /= 21) error stop 7
    if (b%x /= 10) error stop 8
    if (b%x_() /= 20) error stop 9
    if (b%g(4) /= 34) error stop 10
    if (b%g_(4) /= 34) error stop 11
    b = prog_t(22)
    if (b%x /= 22) error stop 12
    print *, a%x, a%g(), b%x, b%g(4)
end program
