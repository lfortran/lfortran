module class_prefix_return_err_01_mod
    implicit none
    type :: t
        integer :: x = 0
    end type
contains
    class(t) function bad_class_t()
        bad_class_t = t(1)
    end function

    class(*) function bad_class_star()
        bad_class_star = 1
    end function
end module
