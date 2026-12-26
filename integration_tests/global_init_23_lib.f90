module global_init_23_lib
    implicit none
    type :: item_t
        character(len=3) :: tag = "abc"
    end type
    type(item_t), target :: items(3)
end module
