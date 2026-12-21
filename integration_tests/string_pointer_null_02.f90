module string_pointer_null_02_mod
    implicit none
contains
    subroutine take1(base)
        character(len=1), pointer, intent(in) :: base
        if (associated(base)) error stop 1
    end subroutine

    subroutine take5(base)
        character(len=5), pointer, intent(in) :: base
        if (associated(base)) error stop 2
    end subroutine

    subroutine take_deferred(base)
        character(len=:), pointer, intent(in) :: base
        if (associated(base)) error stop 3
    end subroutine

    logical function is_null(base)
        character(len=1), pointer, intent(in) :: base
        is_null = .not. associated(base)
    end function
end module

program string_pointer_null_02
    use string_pointer_null_02_mod
    implicit none
    character(len=1), pointer :: c
    call take1(null())
    call take5(null())
    call take_deferred(null())
    call take1(null(c))
    call take1(base=null())
    if (.not. is_null(null())) error stop 4
    print *, "ok"
end program
