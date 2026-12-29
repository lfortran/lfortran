! A type-bound procedure is bound to a specific procedure that has the name of a
! generic interface of the module
module generic_name_22_m
    implicit none
    type :: t
        integer :: i = 3
    contains
        procedure :: get
        procedure :: get2 => get
        generic :: gg => get
        procedure, nopass :: twice => double
        procedure, nopass :: double
    end type
    type, extends(t) :: e
    contains
        procedure :: get => get_e
    end type
    interface get
        module procedure get, get_i
    end interface
    interface double
        module procedure double
    end interface
contains
    integer function double(x)
        integer, intent(in) :: x
        double = 2*x
    end function
    integer function get(x)
        class(t), intent(in) :: x
        get = x%i
    end function
    integer function get_e(x)
        class(e), intent(in) :: x
        get_e = x%i*10
    end function
    integer function get_i(x)
        integer, intent(in) :: x
        get_i = -x
    end function
end module
module generic_name_22_n
    use generic_name_22_m
    implicit none
    type, extends(e) :: e2
    contains
        procedure :: other => get_other
    end type
contains
    integer function get_other(x)
        class(e2), intent(in) :: x
        get_other = get(x) + get(4)
    end function
end module
program generic_name_22
    use generic_name_22_n
    implicit none
    type(e2) :: v
    class(t), allocatable :: w
    allocate(e :: w)
    if (v%get() /= 30 .or. v%get2() /= 3 .or. v%gg() /= 30) error stop
    if (v%other() /= -1) error stop
    if (w%get() /= 30 .or. w%get2() /= 3 .or. get(w) /= 3) error stop
    if (v%twice(4) /= 8 .or. w%double(5) /= 10 .or. double(6) /= 12) error stop
end program
