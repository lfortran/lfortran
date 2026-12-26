! The main program and a module beside it use a module of a shared library. The
! library initializes it, once, and all of them see the same variables.
module global_init_21_m
    use global_init_21_lib, only: items
    implicit none
    character(len=3), pointer :: tag => items(2)%tag
    integer :: b(300) = 7
end module

program global_init_21
    use global_init_21_lib, only: a, t, last, items, global_init_21_change
    use global_init_21_m, only: tag, b
    implicit none
    if (any(a /= 1)) error stop 1
    if (.not. associated(last, t(300))) error stop 2
    if (last /= 5) error stop 3
    if (any(b /= 7)) error stop 4
    if (.not. associated(tag)) error stop 5
    if (tag /= "abc") error stop 6
    a(1) = 50
    call global_init_21_change()
    if (a(1) /= 50 .or. a(300) /= 2) error stop 7
    if (last /= 6 .or. t(300) /= 6) error stop 8
    if (tag /= "xyz" .or. items(1)%tag /= "abc") error stop 9
end program
