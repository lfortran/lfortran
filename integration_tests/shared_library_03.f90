program shared_library_03
    use shared_library_03_mod, only: t, set_value, reset_value
    implicit none
    type(t) :: a

    if (a%i /= 7) error stop
    if (allocated(a%v)) error stop

    call set_value(a, 42)
    if (a%i /= 42) error stop
    if (.not. allocated(a%v)) error stop
    if (a%v /= 42) error stop

    call reset_value(a)
    if (a%i /= 7) error stop
    if (allocated(a%v)) error stop

    print *, "ok"
end program
