module procedure_pointer_59_iface
    implicit none

    abstract interface
        function op_func(a, b) result(res)
            integer, intent(in) :: a
            integer, intent(in), optional :: b
            integer :: res
        end function op_func
    end interface

end module procedure_pointer_59_iface
