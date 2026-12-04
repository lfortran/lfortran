module separate_compilation_77a_mod
    implicit none
    interface add_null
        module procedure add_null
    end interface
    integer :: mod_offset = 10
contains
    function add_null(x) result(y)
        integer, intent(in) :: x
        integer :: y
        y = x + 1
    end function

    function add_offset(x) result(y)
        integer, intent(in) :: x
        integer :: y
        y = x + mod_offset
    end function
end module separate_compilation_77a_mod
