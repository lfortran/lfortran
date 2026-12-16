module derived_types_271_m
    implicit none

    type :: String
        character(:), allocatable :: s
    end type String

    interface String
        module procedure new_string
    end interface String

contains

    function new_string(s)
        type(String) :: new_string
        character(*), intent(in) :: s
        new_string%s = s
    end function new_string

    ! character dummy argument named like the type and its generic
    logical function starts_with_dash(string)
        character(len=*), intent(in) :: string
        starts_with_dash = (string(1:1) == '-')
    end function starts_with_dash

    ! local character variable named like the type and its generic
    function middle(arg) result(r)
        character(len=*), intent(in) :: arg
        character(len=2) :: r
        character(len=4) :: string
        string = arg
        string(2:3) = string(3:4)
        r = string(2:3)
    end function middle

    ! array dummy argument named like the type and its generic
    integer function second(string)
        integer, intent(in) :: string(:)
        second = string(2)
    end function second

    ! the generic and the type remain usable where no local entity hides them
    function length(arg) result(r)
        character(len=*), intent(in) :: arg
        integer :: r
        type(String) :: t
        t = String(arg)
        r = len(t%s)
    end function length

    function from_length(n) result(r)
        integer, intent(in) :: n
        type(String) :: r
        r%s = repeat('x', n)
    end function from_length

    integer function stored_length(t)
        type(String), intent(in) :: t
        stored_length = len(t%s)
    end function stored_length

    ! a generic declared in a procedure extends the generic of its host, it
    ! does not hide it: the reference is to new_string
    integer function extended_generic(arg)
        character(len=*), intent(in) :: arg
        interface String
            module procedure from_length
        end interface String
        extended_generic = stored_length(String(arg))
    end function extended_generic

end module derived_types_271_m

module derived_types_271_area_m
    implicit none

    ! a generic interface named like a function, here an external one
    interface
        integer function area(n)
            integer, intent(in) :: n
        end function area
    end interface

    interface area
        procedure area
        module procedure area_real
    end interface area

contains

    real function area_real(x)
        real, intent(in) :: x
        area_real = x * x
    end function area_real

    ! array dummy argument named like the function and its generic
    integer function second_area(area)
        integer, intent(in) :: area(:)
        second_area = area(2)
    end function second_area

    ! the generic remains usable where no local entity hides it
    real function both_areas()
        both_areas = area(2) + area(1.5)
    end function both_areas

    integer function area_logical(b)
        logical, intent(in) :: b
        area_logical = merge(1, 0, b)
    end function area_logical

    ! a generic declared in a procedure extends the generic of its host
    real function extended_areas()
        interface area
            module procedure area_logical
        end interface area
        extended_areas = area(3) + area(0.5)
    end function extended_areas

end module derived_types_271_area_m

program derived_types_271
    use derived_types_271_m
    use derived_types_271_area_m
    implicit none
    type(String) :: t

    if (.not. starts_with_dash('-x')) error stop 1
    if (starts_with_dash('x-')) error stop 2
    if (middle('abcd') /= 'cd') error stop 3
    if (second([10, 20, 30]) /= 20) error stop 4
    if (length('hello') /= 5) error stop 5

    t = String('abc')
    if (t%s /= 'abc') error stop 6

    ! the type and its generic are use associated into the host
    if (first_char('qrs') /= 'q') error stop 7
    if (sum_ends([4, 5, 6]) /= 10) error stop 8
    if (local_array() /= 42) error stop 9
    if (host_generic('wxyz') /= 4) error stop 10

    ! a function and its generic: the array element, not area(2) == 4
    if (second_area([1, 5]) /= 5) error stop 11
    if (abs(both_areas() - 6.25) > 1e-6) error stop 12
    if (last_area([10, 20]) /= 20) error stop 13

    ! a generic of an inner scope does not hide the generic of its host
    if (extended_generic('abcde') /= 5) error stop 14
    if (extended_host_generic('abcdef') /= 6) error stop 15
    if (abs(extended_areas() - 9.25) > 1e-6) error stop 16

    print *, "ok"

contains

    function first_char(string) result(r)
        character(len=*), intent(in) :: string
        character(len=1) :: r
        r = string(1:1)
    end function first_char

    integer function sum_ends(string)
        integer, intent(in) :: string(3)
        sum_ends = string(1) + string(3)
    end function sum_ends

    integer function local_array()
        integer :: string(2)
        string(1) = 40
        string(2) = 2
        local_array = string(1) + string(2)
    end function local_array

    integer function host_generic(arg)
        character(len=*), intent(in) :: arg
        type(String) :: u
        u = String(arg)
        host_generic = len(u%s)
    end function host_generic

    integer function last_area(area)
        integer, intent(in) :: area(2)
        last_area = area(2)
    end function last_area

    integer function extended_host_generic(arg)
        character(len=*), intent(in) :: arg
        interface String
            module procedure from_length
        end interface String
        extended_host_generic = stored_length(String(arg))
    end function extended_host_generic

end program derived_types_271

integer function area(n)
    implicit none
    integer, intent(in) :: n
    area = n * n
end function area
