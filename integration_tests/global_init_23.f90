! The storage of the target is set up at startup, by the library. The
! initializer of this module needs it. The main program is in
! global_init_23_c.c.
module global_init_23
    use iso_c_binding, only: c_int
    use global_init_23_lib, only: items
    implicit none
    character(len=3), pointer :: tag => items(2)%tag

contains

    integer(c_int) function global_init_23_check() bind(c)
        global_init_23_check = 0
        if (.not. associated(tag)) then
            global_init_23_check = 1
        else if (tag /= "abc") then
            global_init_23_check = 2
        else
            items(2)%tag = "xyz"
            if (tag /= "xyz") global_init_23_check = 3
        end if
    end function global_init_23_check

end module global_init_23
