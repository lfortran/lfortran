module global_init_20_t
    implicit none
    type :: item_t
        character(len=3) :: tag = "abc"
        integer :: k(2) = [1, 2]
    end type
    type(item_t), target :: items(2)
    type(item_t), target :: given(2) = [item_t("one", [1, 1]), item_t("two", [2, 2])]
end module global_init_20_t
