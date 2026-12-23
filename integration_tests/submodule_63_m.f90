module submodule_63_m
    implicit none
    integer, protected :: x = 0
    integer, protected :: arr(3) = 0
    interface
        module subroutine set_x(v)
            integer, intent(in) :: v
        end subroutine
        module subroutine set_arr(v)
            integer, intent(in) :: v
        end subroutine
    end interface
end module
