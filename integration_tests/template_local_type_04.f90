! Generic bindings of derived types declared in templated procedures. A local
! type that extends a type of the host names an inherited specific binding
! in a generic, also when that specific names a later module procedure. A
! templated procedure is instantiated before its definition, by an earlier
! module procedure or by an internal procedure of the main program.

module template_local_type_04_procs
    implicit none
contains
    integer function seven()
        seven = 7
    end function
end module

module template_local_type_04_m
    implicit none
    type :: p
    contains
        procedure, nopass :: get
        procedure, nopass :: later
    end type
contains
    integer function get()
        get = 5
    end function

    integer function use_tf()
        use_tf = tf{real}(1.0)
    end function

    integer function use_ts()
        call ts{integer}(1, use_ts)
    end function

    ! A local type extends a type of the module
    template function tf{t}(x) result(r)
        deferred type :: t
        type(t), intent(in) :: x
        integer :: r
        type, extends(p) :: c
        contains
            generic :: g => get
            generic :: h => later
        end type
        type(c) :: a
        r = 10*a%g() + a%h()
    end function

    template subroutine ts{t}(x, r)
        deferred type :: t
        type(t), intent(in) :: x
        integer, intent(out) :: r
        type, extends(p) :: c
        contains
            generic :: g => get
        end type
        type(c) :: a
        r = a%g()
    end subroutine

    ! A self-contained local type
    template function tself{t}(x) result(r)
        deferred type :: t
        type(t), intent(in) :: x
        integer :: r
        type :: c
        contains
            procedure, nopass :: get
            generic :: g => get
        end type
        type(c) :: a
        r = a%g()
    end function

    integer function use_tself()
        use_tself = tself{real}(1.0)
    end function

    integer function later()
        later = 3
    end function
end module

program template_local_type_04
    use template_local_type_04_m
    use template_local_type_04_procs, only: seven
    implicit none
    type :: q
    contains
        procedure, nopass :: seven
    end type
    print *, use_tf(), use_ts(), use_tself(), helper(), tq{real}(1.0)
    if (use_tf() /= 53) error stop
    if (use_ts() /= 5) error stop
    if (use_tself() /= 5) error stop
    if (helper() /= 7) error stop
    if (tq{real}(1.0) /= 7) error stop
contains
    integer function helper()
        helper = tg{integer}(1)
    end function

    ! A self-contained local type
    template function tg{t}(x) result(r)
        deferred type :: t
        type(t), intent(in) :: x
        integer :: r
        type :: c
        contains
            procedure, nopass :: seven
            generic :: g => seven
        end type
        type(c) :: a
        r = a%g()
    end function

    ! A local type extends a type of the main program
    template function tq{t}(x) result(r)
        deferred type :: t
        type(t), intent(in) :: x
        integer :: r
        type, extends(q) :: c
        contains
            generic :: g => seven
        end type
        type(c) :: a
        r = a%g()
    end function
end program
