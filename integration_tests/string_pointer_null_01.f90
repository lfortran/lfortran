program string_pointer_null_01
    implicit none
    character(len=16), target :: t = 'hello'
    call test_sptr(t, .true.)
    call test_sptr(t, .false.)
    print *, "ok"
contains
    subroutine test_sptr(src, first_call)
        character(len=16), target, intent(in) :: src
        logical, intent(in) :: first_call
        character(len=16), pointer :: sptr => null()
        if (first_call) then
            if (associated(sptr)) error stop 1
            sptr => src
            if (.not. associated(sptr)) error stop 2
            if (trim(sptr) /= 'hello') error stop 3
        else
            if (.not. associated(sptr)) error stop 4
            if (trim(sptr) /= 'hello') error stop 5
        end if
    end subroutine
end program
