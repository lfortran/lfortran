module multi_file_module_variable_06_m
    use multi_file_module_variable_06_util, only: seven
    implicit none
    type :: t
        integer :: a = 5
    contains
        procedure :: get
    end type t
contains
    integer function get(self)
        class(t), intent(in) :: self
        get = self%a + seven()
    end function get
end module multi_file_module_variable_06_m
