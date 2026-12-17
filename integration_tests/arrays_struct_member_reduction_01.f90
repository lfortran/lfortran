program arrays_struct_member_reduction_01
    implicit none
    type :: pot_t
        integer, pointer :: ptype(:) => null()
        real(8), pointer :: vals(:) => null()
    end type

    type(pot_t), target :: p_storage
    type(pot_t), pointer :: pot
    integer, target :: tarr(5) = [1, 2, 3, 4, 5]
    real(8), target :: varr(5) = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    logical :: found_3, found_9, all_pos
    real(8) :: total

    p_storage%ptype => tarr
    p_storage%vals => varr
    pot => p_storage

    found_3 = any(pot%ptype == 3)
    found_9 = any(pot%ptype == 9)
    all_pos = all(pot%ptype > 0)
    total = sum(pot%vals * 2.0d0)

    if (.not. found_3) error stop 1
    if (found_9) error stop 2
    if (.not. all_pos) error stop 3
    if (abs(total - 30.0d0) > 1.0d-12) error stop 4
    print *, "ok"
end program
