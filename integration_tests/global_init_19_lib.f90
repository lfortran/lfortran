module global_init_19_a
    implicit none
    type :: item_t
        integer :: id = 5
    end type
    integer :: vals(300) = 7
    type(item_t), target :: items(2) = item_t(11)
end module global_init_19_a

module global_init_19_b
    use global_init_19_a
    implicit none
    type(item_t), pointer :: p(:) => items
    integer :: more(300) = 8
end module global_init_19_b

subroutine global_init_19_check(step)
    use global_init_19_b
    implicit none
    integer, intent(in) :: step

    if (.not. associated(p)) error stop 1
    if (p(2)%id /= 11) error stop 2
    if (sum(vals) /= 2100 + step) error stop 3
    if (any(more /= 8)) error stop 4
    vals(1) = vals(1) + 1
end subroutine global_init_19_check
