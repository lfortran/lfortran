module global_init_21_lib
    implicit none
    type :: item_t
        character(len=3) :: tag = "abc"
    end type
    integer :: a(300) = 1
    integer, target :: t(300) = 5
    integer, pointer :: last => t(300)
    type(item_t), target :: items(2)
contains
    subroutine global_init_21_change()
        a(300) = a(300) + 1
        last = 6
        items(2)%tag = "xyz"
    end subroutine
end module
