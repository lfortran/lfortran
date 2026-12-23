module global_init_10_m2
    use global_init_10_m
    implicit none

    real(8) :: a2(300) = 3.25d0
end module global_init_10_m2

subroutine global_init_10_check(step)
    use global_init_10_m
    use global_init_10_m2
    implicit none
    integer, intent(in) :: step

    if (step == 1) then
        if (any(ai /= 1)) error stop 1
        if (any(ar8 /= 2.5d0)) error stop 2
        if (items(1)%tag /= "ok10" .or. items(2)%tag /= "ok10") error stop 3
        if (any(a2 /= 3.25d0)) error stop 4
        ai(1) = 42
        a2(1) = -1.0d0
    else
        if (ai(1) /= 42 .or. ai(257) /= 1) error stop 5
        if (a2(1) /= -1.0d0 .or. a2(300) /= 3.25d0) error stop 6
    end if
end subroutine global_init_10_check
