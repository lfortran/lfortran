program c_string_save_01
    implicit none
    call test_uninit_save(1)
    call test_uninit_save(2)
    call test_uninit_save(3)

    call test_init_save(1)
    call test_init_save(2)

    call test_alloc_save(1)
    call test_alloc_save(2)
contains
    subroutine test_uninit_save(step)
        integer, intent(in) :: step
        character(4), save :: s
        if (step == 1) then
            s = "abcd"
        else if (step == 2) then
            if (s /= "abcd") error stop 1
            s = "wxyz"
        else
            if (s /= "wxyz") error stop 2
        end if
    end subroutine

    subroutine test_init_save(step)
        integer, intent(in) :: step
        character(4), save :: s = "init"
        if (step == 1) then
            if (s /= "init") error stop 3
            s = "done"
        else
            if (s /= "done") error stop 4
        end if
    end subroutine

    subroutine test_alloc_save(step)
        integer, intent(in) :: step
        character(len=:), allocatable, save :: s
        if (step == 1) then
            s = "saved"
        else
            if (.not. allocated(s)) error stop 5
            if (s /= "saved") error stop 6
            deallocate(s)
        end if
    end subroutine
end program
