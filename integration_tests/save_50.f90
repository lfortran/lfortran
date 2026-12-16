module save_50_mod
    implicit none
    character(len=5), allocatable :: mod_s
contains
    subroutine check_unallocated_len(s, expected_len)
        character(len=*), allocatable, intent(in) :: s
        integer, intent(in) :: expected_len
        if (allocated(s)) error stop 1
        if (len(s) /= expected_len) error stop 2
    end subroutine

    subroutine sub_alloc_save(step)
        integer, intent(in) :: step
        character(len=5), allocatable, save :: sub_s
        character(len=:), allocatable, save :: sub_ds

        if (step == 1) then
            if (allocated(sub_s)) error stop 3
            if (len(sub_s) /= 5) error stop 4
            if (allocated(sub_ds)) error stop 5
            allocate(sub_s)
            if (.not. allocated(sub_s)) error stop 6
            sub_s = "hi"
            if (sub_s /= "hi   ") error stop 7
            sub_ds = "world"
        else if (step == 2) then
            if (.not. allocated(sub_s)) error stop 8
            if (sub_s /= "hi   ") error stop 9
            if (.not. allocated(sub_ds)) error stop 10
            if (sub_ds /= "world") error stop 11
            deallocate(sub_s)
            deallocate(sub_ds)
            if (allocated(sub_s)) error stop 12
            if (allocated(sub_ds)) error stop 13
        end if
    end subroutine

    subroutine sub_ptr_save(step)
        integer, intent(in) :: step
        character(len=4), target, save :: tgt = "abcd"
        character(len=4), pointer, save :: sp => null()

        if (step == 1) then
            if (associated(sp)) error stop 14
            sp => tgt
            if (.not. associated(sp)) error stop 15
            if (sp /= "abcd") error stop 16
        else if (step == 2) then
            if (.not. associated(sp)) error stop 17
            if (sp /= "abcd") error stop 18
            nullify(sp)
            if (associated(sp)) error stop 19
        end if
    end subroutine
end module save_50_mod

program save_50
    use save_50_mod
    implicit none
    character(len=1), allocatable, save :: s

    if (allocated(s)) error stop 20
    if (len(s) /= 1) error stop 21
    call check_unallocated_len(s, 1)
    allocate(s)
    if (.not. allocated(s)) error stop 22
    s = "x"
    if (s /= "x") error stop 23
    deallocate(s)
    if (allocated(s)) error stop 24

    if (allocated(mod_s)) error stop 25
    call check_unallocated_len(mod_s, 5)
    allocate(mod_s)
    mod_s = "abc"
    if (mod_s /= "abc  ") error stop 26
    deallocate(mod_s)
    if (allocated(mod_s)) error stop 27

    call sub_alloc_save(1)
    call sub_alloc_save(2)

    call sub_ptr_save(1)
    call sub_ptr_save(2)
end program save_50
