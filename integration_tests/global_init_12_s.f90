module global_init_12_m2
    use global_init_12_m
    implicit none

    integer :: a2(260) = 9
end module global_init_12_m2

subroutine global_init_12_check(step)
    use global_init_12_m
    use global_init_12_m2
    implicit none
    integer, intent(in) :: step

    if (step == 1) then
        if (any(ai /= 5)) error stop 1
        if (any(ar8 /= 1.25d0)) error stop 2
        if (any(a2 /= 9)) error stop 3
        ai(1) = 77
        a2(1) = 66
    else
        if (ai(1) /= 77 .or. ai(257) /= 5) error stop 4
        if (a2(1) /= 66 .or. a2(260) /= 9) error stop 5
    end if
end subroutine global_init_12_check
