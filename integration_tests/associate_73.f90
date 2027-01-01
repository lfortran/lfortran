! F2018 9.1 (R902) / 11.1.3.3: a function reference returning a data pointer is
! a variable with the POINTER attribute, so an associate name bound to it in an
! ASSOCIATE construct has the TARGET attribute and is a valid TARGET= argument
! to ASSOCIATED. (GFortran 16.2 currently rejects this valid F2018 construct.)
program associate_73
    implicit none

    type :: box
        integer :: x = 7
    end type

    type(box), target :: b1, b2
    type(box), pointer :: p1, p2
    integer, target :: i1 = 42, i2 = 42
    integer, pointer :: ip1, ip2

    p1 => b1
    p2 => b2
    ip1 => i1
    ip2 => i2

    associate (a => get_box_ptr())
        if (.not. associated(p1, a)) error stop 1
        if (associated(p2, a)) error stop 2
        associate (a2 => a)
            if (.not. associated(p1, a2)) error stop 3
            if (associated(p2, a2)) error stop 4
        end associate
    end associate

    associate (a => get_int_ptr())
        if (.not. associated(ip1, a)) error stop 5
        if (associated(ip2, a)) error stop 6
    end associate

    print *, "ok"
contains

    function get_box_ptr() result(res)
        type(box), pointer :: res
        res => b1
    end function

    function get_int_ptr() result(res)
        integer, pointer :: res
        res => i1
    end function

end program associate_73
