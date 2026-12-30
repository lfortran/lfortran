module global_init_20_m
    use global_init_20_t, only: items, given
    implicit none
    character(len=3), pointer :: tag => items(2)%tag
    integer, pointer :: k => items(1)%k(2)
    character(len=3), pointer :: given_tag => given(2)%tag
end module global_init_20_m

subroutine global_init_20_check()
    use global_init_20_m, only: tag, given_tag
    use global_init_20_t, only: items
    implicit none
    if (.not. associated(given_tag)) error stop 5
    if (given_tag /= "two") error stop 6
    items(2)%tag = "new"
    if (tag /= "new") error stop 7
end subroutine
