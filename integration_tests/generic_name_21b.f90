module generic_name_21_a
    implicit none
contains
    integer function f(x)
        integer, intent(in) :: x
        f = x + 1
    end function

    subroutine s(x)
        integer, intent(out) :: x
        x = 1
    end subroutine
end module

module generic_name_21_b
    use generic_name_21_a, only: f, s
    implicit none
    interface f
        module procedure f, f_real
    end interface
    interface s
        module procedure s, s_real
    end interface
contains
    integer function f_real(x)
        real, intent(in) :: x
        f_real = 100 + nint(x)
    end function

    subroutine s_real(x)
        real, intent(out) :: x
        x = 2
    end subroutine
end module

module generic_name_21_c
    implicit none
    interface f
        module procedure f_logical
    end interface
contains
    integer function f_logical(x)
        logical, intent(in) :: x
        f_logical = merge(1000, 2000, x)
    end function
end module

! Accesses the procedure and the generic interface, and passes both on
module generic_name_21_d
    use generic_name_21_a
    use generic_name_21_b
    implicit none
end module
