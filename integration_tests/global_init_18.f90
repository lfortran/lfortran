! This file has no program: the main program is in global_init_18_c.c.
module global_init_18
    use iso_c_binding, only: c_int
    implicit none

    type :: item_t
        integer :: id = 5
        character(len=3) :: tag = "abc"
    end type

    integer, target :: vals(300) = 7
    type(item_t) :: items(2) = item_t(11, "xyz")
    integer, pointer :: p => vals(300)

contains

    integer(c_int) function global_init_18_check() bind(c)
        global_init_18_check = 0
        if (any(vals /= 7)) global_init_18_check = 1
        if (any(items%id /= 11)) global_init_18_check = 2
        if (items(2)%tag /= "xyz") global_init_18_check = 3
        if (.not. associated(p, vals(300))) global_init_18_check = 4
    end function global_init_18_check

end module global_init_18
