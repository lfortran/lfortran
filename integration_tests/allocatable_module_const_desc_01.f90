program allocatable_module_const_desc_01
    use allocatable_module_const_desc_01_mod
    implicit none
    integer :: i
    real(8) :: s, expected

    ! Initially unallocated (companion descriptor must be zero-initialized)
    if (allocated(mod_vals)) error stop 1
    if (allocated(mod_mat)) error stop 2
    if (allocated(mod_flags)) error stop 3

    call init_arrays(6)
    if (.not. allocated(mod_vals)) error stop 4
    if (size(mod_vals) /= 6) error stop 5
    if (size(mod_mat, 1) /= 6 .or. size(mod_mat, 2) /= 2) error stop 6

    ! Conditional read inside a loop from module procedure
    s = conditional_sum(6, 1)
    ! Odd indices: i = 1, 3, 5
    ! mod_vals(i) = 1.5, 4.5, 7.5 -> sum = 13.5
    ! mod_mat(i,1) = 11, 31, 51 -> sum = 93.0
    expected = 106.5d0
    if (abs(s - expected) > 1.0d-12) error stop 7

    ! Direct conditional read from main program across separate compilation unit
    s = 0.0d0
    do i = 1, size(mod_vals)
        if (mod_flags(i) == 0) then
            s = s + mod_vals(i) + mod_mat(i, 2)
        end if
    end do
    ! Even indices: i = 2, 4, 6
    ! mod_vals(i) = 3.0, 6.0, 9.0 -> sum = 18.0
    ! mod_mat(i,2) = 22, 42, 62 -> sum = 126.0
    expected = 144.0d0
    if (abs(s - expected) > 1.0d-12) error stop 8

    ! Reallocate via move_alloc
    call grow_with_move_alloc(8)
    if (size(mod_vals) /= 8) error stop 9
    if (abs(mod_vals(1) - 1.5d0) > 1.0d-12) error stop 10
    if (abs(mod_vals(7) - 14.0d0) > 1.0d-12) error stop 11
    if (abs(mod_vals(8) - 16.0d0) > 1.0d-12) error stop 12

    ! Reallocate via deallocate + allocate
    call reset_and_reallocate(4)
    if (size(mod_vals) /= 4) error stop 13
    s = conditional_sum(4, 1)
    ! i = 1..4: mod_vals(i) = 3, 6, 9, 12 (sum 30); mod_mat(i,1) = 1, 2, 3, 4 (sum 10)
    expected = 40.0d0
    if (abs(s - expected) > 1.0d-12) error stop 14

    ! Deallocate from main program
    deallocate(mod_vals, mod_mat, mod_flags)
    if (allocated(mod_vals)) error stop 15
    if (allocated(mod_mat)) error stop 16
    if (allocated(mod_flags)) error stop 17

    print *, "ok"
end program allocatable_module_const_desc_01
