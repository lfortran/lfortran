! A procedure that use-associates only an entity of another module that has a
! generic interface of its own name: the name is generic in the procedure, so
! a reference that matches a specific of the host generic resolves to it.
module derived_types_270_m
    implicit none

    type :: string
        integer :: n = 0
    end type string

    interface string
        module procedure new_string
    end interface string

    type :: area
        integer :: n = 0
    end type area

    interface area
        module procedure new_area
    end interface area

contains

    function new_string(c) result(r)
        character(*), intent(in) :: c
        type(string) :: r
        r%n = len(c)
    end function new_string

    integer function string_n(t)
        type(string), intent(in) :: t
        string_n = t%n
    end function string_n

    function new_area(c) result(r)
        character(*), intent(in) :: c
        type(area) :: r
        r%n = len(c)
    end function new_area

    integer function area_n(t)
        type(area), intent(in) :: t
        area_n = t%n
    end function area_n

end module derived_types_270_m

module derived_types_270_other
    implicit none

    ! another derived type with a generic interface of its name
    type :: string
        real :: x = 0.0
    end type string

    interface string
        module procedure other_string
    end interface string

    ! a generic interface named like an external function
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

    function other_string(l) result(r)
        logical, intent(in) :: l
        type(string) :: r
        r%x = merge(1.5, 2.5, l)
    end function other_string

    real function area_real(x)
        real, intent(in) :: x
        area_real = x * x
    end function area_real

end module derived_types_270_other

program derived_types_270
    use derived_types_270_m
    implicit none

    call other_type_and_generic()
    call other_function_and_generic()
    print *, "ok"

contains

    ! `string` is the type of derived_types_270_other here, new_string is a
    ! specific of the host generic
    subroutine other_type_and_generic()
        use derived_types_270_other, only: string
        type(string) :: v
        v%x = 2.5
        if (string_n(string('abcd')) /= 4) error stop 1
        if (abs(v%x - 2.5) > 1e-6) error stop 2
    end subroutine other_type_and_generic

    ! `area` is the generic of derived_types_270_other here, new_area is a
    ! specific of the host generic
    subroutine other_function_and_generic()
        use derived_types_270_other, only: area
        if (area_n(area('abc')) /= 3) error stop 3
    end subroutine other_function_and_generic

end program derived_types_270

integer function area(n)
    implicit none
    integer, intent(in) :: n
    area = n * n
end function area
