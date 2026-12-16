! Calling a derived-type procedure pointer component as a function must
! validate argument count and argument types against its declared interface.
program proc_ptr_component_call_args_01
    implicit none
    type :: holder
        integer :: base = 10
        procedure(add_nopass_iface), pointer, nopass :: fn => null()
        procedure(add_pass_iface), pointer, pass(self) :: pfn => null()
    end type
    abstract interface
        function add_nopass_iface(x, y) result(r)
            integer, intent(in) :: x, y
            integer :: r
        end function
        function add_pass_iface(self, x, y) result(r)
            import :: holder
            class(holder), intent(in) :: self
            integer, intent(in) :: x, y
            integer :: r
        end function
    end interface
    type(holder) :: h
    integer :: res
    h%fn => add_nopass
    h%pfn => add_pass
    res = h%fn(1, 2, 3)
    res = h%fn(1)
    res = h%fn(1, "bad")
    res = h%pfn(1, 2, 3)
    res = h%pfn(1)
    print *, res
contains
    function add_nopass(x, y) result(r)
        integer, intent(in) :: x, y
        integer :: r
        r = x + y
    end function
    function add_pass(self, x, y) result(r)
        class(holder), intent(in) :: self
        integer, intent(in) :: x, y
        integer :: r
        r = self%base + x + y
    end function
end program
