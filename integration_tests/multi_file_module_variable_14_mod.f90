module multi_file_module_variable_14_m
    implicit none
    integer :: k = 5
    interface
        module subroutine bump(r)
            integer, intent(out) :: r
        end subroutine bump
    end interface
end module multi_file_module_variable_14_m
