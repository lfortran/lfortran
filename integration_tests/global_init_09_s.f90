! Second translation unit depending on `global_init_09_m`, with its own
! separately compiled module and an external subroutine that checks both
! modules' initial values.
module global_init_09_m2
    use global_init_09_m
    implicit none

    real(8) :: a2(300) = 3.25d0
end module global_init_09_m2

subroutine global_init_09_check(step)
    use global_init_09_m
    use global_init_09_m2
    implicit none
    integer, intent(in) :: step

    if (step == 1) then
        if (any(ai /= 1)) error stop 1
        if (any(ar4 /= 2.5)) error stop 2
        if (any(ar8 /= 1.5d0)) error stop 3
        if (.not. all(al)) error stop 4
        if (any(ac /= (1.5d0, -2.5d0))) error stop 5
        if (any(as /= "abcd")) error stop 6
        if (any(a2 /= 3.25d0)) error stop 7

        ai(1) = 99
        ar8(1) = -1.0d0
        a2(1) = -2.0d0
    else
        if (ai(1) /= 99 .or. ai(257) /= 1) error stop 8
        if (ar8(1) /= -1.0d0 .or. ar8(512) /= 1.5d0) error stop 9
        if (a2(1) /= -2.0d0 .or. a2(300) /= 3.25d0) error stop 10
    end if
end subroutine global_init_09_check
