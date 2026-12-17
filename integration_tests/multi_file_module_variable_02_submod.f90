submodule (multi_file_module_variable_02_m) multi_file_module_variable_02_s
    implicit none
contains
    module subroutine bump(r)
        integer, intent(out) :: r
        k = k + 1
        r = k + 10
    end subroutine bump
    module integer function twice(a)
        integer, intent(in) :: a
        twice = 2 * a
    end function twice
end submodule multi_file_module_variable_02_s
