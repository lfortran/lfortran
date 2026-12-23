! C_LOC of character pointer arrays (and scalar character pointers) returns
! the address of the first character byte, not the address of the internal
! string descriptor.
module iso_c_binding_10_mod
    use, intrinsic :: iso_c_binding, only: c_loc, c_associated, c_f_pointer, &
        c_ptr, c_int
    implicit none

    type :: char_ptr_box_t
        character(len=4), pointer :: sp => null()
        character(len=4), pointer :: pa(:) => null()
    end type

    character(len=4), target :: mod_s4(8)

contains

    function get_pa() result(p)
        character(len=4), pointer :: p(:)
        p => mod_s4(3:6)
    end function

    function get_sp() result(p)
        character(len=4), pointer :: p
        p => mod_s4(3)
    end function

    subroutine check_dummies(p_arr, p_arr_c, p_scal, exp_arr, exp_scal)
        character(len=4), pointer, intent(in) :: p_arr(:)
        character(len=4), pointer, contiguous, intent(in) :: p_arr_c(:)
        character(len=4), pointer, intent(in) :: p_scal
        type(c_ptr), intent(in) :: exp_arr, exp_scal
        if (.not. c_associated(c_loc(p_arr), exp_arr)) error stop 10
        if (.not. c_associated(c_loc(p_arr_c), exp_arr)) error stop 11
        if (.not. c_associated(c_loc(p_scal), exp_scal)) error stop 12
    end subroutine

end module

program iso_c_binding_10
    use, intrinsic :: iso_c_binding, only: c_loc, c_associated, c_f_pointer, &
        c_ptr, c_int
    use iso_c_binding_10_mod
    implicit none

    character, target :: pool(64)
    character, pointer :: cp(:)
    character, pointer :: cp0(:)
    character, pointer :: cp2d(:, :)
    integer(c_int), pointer :: ip(:), ip_ref(:)
    character(len=4), target :: s4(8)
    character(len=4), pointer :: c4(:)
    character(len=4), pointer, contiguous :: c4c(:)
    character(len=4), pointer :: sp
    character(len=4), pointer :: c4_roundtrip(:)
    character(len=:), pointer :: dpa(:)
    character(len=:), pointer :: dp
    type(char_ptr_box_t) :: box
    integer :: i

    ! 1. character(len=1) pointer array: whole array and contiguous sub-slice
    cp => pool
    if (.not. c_associated(c_loc(cp), c_loc(pool))) error stop 1
    if (.not. c_associated(c_loc(cp), c_loc(pool(1)))) error stop 2

    cp => pool(17:32)
    if (.not. c_associated(c_loc(cp), c_loc(pool(17)))) error stop 3

    ! Bounds remapping and rank-2 remapping
    cp0(0:15) => pool(17:32)
    if (.not. c_associated(c_loc(cp0), c_loc(pool(17)))) error stop 4
    cp2d(1:4, 1:4) => pool(17:32)
    if (.not. c_associated(c_loc(cp2d), c_loc(pool(17)))) error stop 5

    ! Scratch-buffer reinterpretation via c_f_pointer(c_loc(cp), ...)
    call c_f_pointer(c_loc(cp), ip, [4])
    ip = [11_c_int, 22_c_int, 33_c_int, 44_c_int]
    call c_f_pointer(c_loc(pool(17)), ip_ref, [4])
    do i = 1, 4
        if (ip_ref(i) /= i * 11_c_int) error stop 6
    end do

    ! 2. character(len=4) pointer array with and without CONTIGUOUS
    s4 = ["aaaa", "bbbb", "cccc", "dddd", "eeee", "ffff", "gggg", "hhhh"]
    c4 => s4
    if (.not. c_associated(c_loc(c4), c_loc(s4(1)))) error stop 7
    c4 => s4(3:6)
    if (.not. c_associated(c_loc(c4), c_loc(s4(3)))) error stop 8

    c4c => s4(3:6)
    if (.not. c_associated(c_loc(c4c), c_loc(s4(3)))) error stop 9

    call c_f_pointer(c_loc(c4c), c4_roundtrip, [4])
    if (c4_roundtrip(1) /= "cccc" .or. c4_roundtrip(4) /= "ffff") error stop 13

    ! 3. Scalar character pointer and deferred-length character pointers
    sp => s4(2)
    if (.not. c_associated(c_loc(sp), c_loc(s4(2)))) error stop 14

    dpa => s4(3:6)
    if (.not. c_associated(c_loc(dpa), c_loc(s4(3)))) error stop 15

    dp => s4(2)
    if (.not. c_associated(c_loc(dp), c_loc(s4(2)))) error stop 16

    ! 4. Derived-type character pointer components (scalar and array)
    box%sp => s4(2)
    box%pa => s4(3:6)
    if (.not. c_associated(c_loc(box%sp), c_loc(s4(2)))) error stop 17
    if (.not. c_associated(c_loc(box%pa), c_loc(s4(3)))) error stop 18

    ! 5. Pointer dummy arguments
    call check_dummies(c4, c4c, sp, c_loc(s4(3)), c_loc(s4(2)))

    ! 6. Pointer-returning functions
    mod_s4 = s4
    if (.not. c_associated(c_loc(get_pa()), c_loc(mod_s4(3)))) error stop 19
    if (.not. c_associated(c_loc(get_sp()), c_loc(mod_s4(3)))) error stop 20

    print *, "ok"
end program
