module modules_sepcomp_maxval_param_01_m1
    implicit none
    type :: item_t
        integer :: val
    end type item_t
    type(item_t), parameter :: items(2) = [item_t(3), item_t(7)]
    integer, parameter :: max_val = maxval(items(:)%val)
end module modules_sepcomp_maxval_param_01_m1
