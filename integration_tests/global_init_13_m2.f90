! Separately compiled module that depends on `global_init_13_m1` (defined in
! the program's translation unit) and has its own runtime-initialized global,
! so its static constructor invokes `global_init_13_m1`'s initializer before
! `main()` runs.
module global_init_13_m2
    use global_init_13_m1
    implicit none

    integer :: vals2(300) = 13
end module global_init_13_m2

subroutine global_init_13_check_m2(step)
    use global_init_13_m1
    use global_init_13_m2
    implicit none
    integer, intent(in) :: step

    if (step == 1) then
        if (any(vals2 /= 13)) error stop 4
        if (items(1)%id /= 11 .or. items(2)%id /= 11) error stop 5
        if (items(1)%tag /= "init" .or. items(2)%tag /= "init") error stop 6
        vals2(1) = 88
    else
        if (vals2(1) /= 88 .or. vals2(300) /= 13) error stop 7
        if (items(1)%id /= 42 .or. items(1)%tag /= "mut!") error stop 8
        if (items(2)%id /= 11 .or. items(2)%tag /= "init") error stop 9
        if (vals(1) /= 99 .or. vals(300) /= 7) error stop 10
    end if
end subroutine global_init_13_check_m2
