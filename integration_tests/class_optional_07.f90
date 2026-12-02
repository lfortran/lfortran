module class_optional_07_mod
    implicit none
    type :: slot
        integer :: id
    end type
contains
    integer function cnt(s)
        type(slot), intent(in), optional :: s(:)
        cnt = -1
        if (present(s)) cnt = size(s)
    end function

    integer function pass_on(c)
        class(slot), intent(in), optional :: c(:)
        pass_on = cnt(c)
    end function
end module

program class_optional_07
    use class_optional_07_mod
    implicit none
    if (pass_on() /= -1) error stop
    print *, "ok"
end program
