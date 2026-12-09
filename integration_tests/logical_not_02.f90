program logical_not_02
    implicit none
    logical, target :: t = .true.
    logical, pointer :: ptr
    ptr => t
    call sub(.not. ptr)
    call sub_opt(flag = .not. ptr)
    if (.not. (.not. ptr) .neqv. .true.) error stop
    t = .false.
    call sub_opt(flag = .not. ptr)
    print *, "ok"
contains
    subroutine sub(x)
        logical, intent(in) :: x
        if (x) error stop
    end subroutine sub
    subroutine sub_opt(flag)
        logical, intent(in), optional :: flag
        if (.not. present(flag)) error stop
        if (flag .neqv. (.not. t)) error stop
    end subroutine sub_opt
end program logical_not_02
