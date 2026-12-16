program procedure_pointer_57
    implicit none
    type :: pair
        integer :: a, b
    end type
    type :: holder
        integer :: base = 100
        procedure(add_nopass_iface), pointer, nopass :: fn => null()
        procedure(add_pass_iface), pointer, pass(self) :: pfn => null()
        procedure(make_arr_iface), pointer, nopass :: mk_arr => null()
        procedure(make_pair_iface), pointer, nopass :: mk_pair => null()
    end type
    abstract interface
        function add_nopass_iface(x, y) result(r)
            integer, intent(in) :: x
            integer, intent(in), optional :: y
            integer :: r
        end function
        function add_pass_iface(self, x, y) result(r)
            import :: holder
            class(holder), intent(in) :: self
            integer, intent(in) :: x
            integer, intent(in), optional :: y
            integer :: r
        end function
        function make_arr_iface(n) result(r)
            integer, intent(in) :: n
            integer :: r(n)
        end function
        function make_pair_iface(x, y) result(p)
            import :: pair
            integer, intent(in) :: x, y
            type(pair) :: p
        end function
    end interface

    type(holder) :: h
    integer :: a(3)
    type(pair) :: p

    h%fn => add_nopass
    h%pfn => add_pass
    h%mk_arr => make_arr
    h%mk_pair => make_pair

    if (h%fn(10) /= 11) error stop 1
    if (h%fn(10, 5) /= 15) error stop 2
    if (h%pfn(10) /= 111) error stop 3
    if (h%pfn(10, 5) /= 115) error stop 4

    a = h%mk_arr(3)
    if (any(a /= [1, 2, 3])) error stop 5

    p = h%mk_pair(7, 8)
    if (p%a /= 7 .or. p%b /= 8) error stop 6

    print *, h%fn(10), h%fn(10, 5), h%pfn(10), h%pfn(10, 5), a, p%a, p%b
contains
    function add_nopass(x, y) result(r)
        integer, intent(in) :: x
        integer, intent(in), optional :: y
        integer :: r
        if (present(y)) then
            r = x + y
        else
            r = x + 1
        end if
    end function
    function add_pass(self, x, y) result(r)
        class(holder), intent(in) :: self
        integer, intent(in) :: x
        integer, intent(in), optional :: y
        integer :: r
        if (present(y)) then
            r = self%base + x + y
        else
            r = self%base + x + 1
        end if
    end function
    function make_arr(n) result(r)
        integer, intent(in) :: n
        integer :: r(n)
        integer :: i
        do i = 1, n
            r(i) = i
        end do
    end function
    function make_pair(x, y) result(p)
        integer, intent(in) :: x, y
        type(pair) :: p
        p = pair(x, y)
    end function
end program
