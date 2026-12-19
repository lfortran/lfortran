module multi_file_module_variable_02_m
    implicit none
    integer :: k = 5
    interface
        module subroutine bump(r)
            integer, intent(out) :: r
        end subroutine bump
        module integer function twice(a)
            integer, intent(in) :: a
        end function twice
    end interface
end module multi_file_module_variable_02_m
