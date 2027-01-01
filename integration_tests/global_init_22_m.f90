module global_init_22_m
    use global_init_22_t, only: labels
    implicit none
    character(len=4), pointer :: text => labels(3)%text
end module global_init_22_m

subroutine global_init_22_check()
    use global_init_22_m, only: text
    implicit none
    if (.not. associated(text)) error stop 1
    if (text /= "east") error stop 2
end subroutine global_init_22_check
