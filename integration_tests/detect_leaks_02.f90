! SAVE allocatable variables (deferred-length character scalars, numeric/derived
! scalars, and program/module SAVE allocatables) must be freed at program exit
! under --detect-leaks without false-positive leak reports (issue #20124).
module detect_leaks_02_mod
    implicit none
    type :: box_t
        character(len=:), allocatable :: label
        integer :: id = 0
    end type box_t
    character(len=:), allocatable, save :: mod_str
contains
    subroutine mod_sub(val, expected_prev)
        character(len=*), intent(in) :: val
        character(len=*), intent(in) :: expected_prev
        character(len=:), allocatable, save :: ms
        if (allocated(ms)) then
            if (ms /= expected_prev) error stop 1
        else
            if (len(expected_prev) /= 0) error stop 2
        end if
        ms = val
    end subroutine mod_sub
end module detect_leaks_02_mod

program detect_leaks_02
    use detect_leaks_02_mod
    implicit none
    character(len=:), allocatable, save :: prog_str
    integer, allocatable, save :: prog_arr(:)

    call sub_str("first", "")
    call sub_str("second_longer", "first")
    call sub_dealloc()
    call sub_scalar_and_struct(1)
    call sub_scalar_and_struct(2)
    call mod_sub("m1", "")
    call mod_sub("m2_longer", "m1")

    block
        character(len=:), allocatable, save :: blk_str
        blk_str = "in_block"
        if (blk_str /= "in_block") error stop 3
    end block

    prog_str = "in_program"
    if (prog_str /= "in_program") error stop 4

    allocate(prog_arr(3))
    prog_arr = [10, 20, 30]
    if (sum(prog_arr) /= 60) error stop 5

    mod_str = "in_module"
    if (mod_str /= "in_module") error stop 6

contains

    subroutine sub_str(val, expected_prev)
        character(len=*), intent(in) :: val
        character(len=*), intent(in) :: expected_prev
        character(len=:), allocatable, save :: s
        if (allocated(s)) then
            if (s /= expected_prev) error stop 10
        else
            if (len(expected_prev) /= 0) error stop 11
        end if
        s = val
    end subroutine sub_str

    subroutine sub_never_called()
        character(len=:), allocatable, save :: unused_str
        integer, allocatable, save :: unused_int
        type(box_t), allocatable, save :: unused_box
        unused_str = "never"
        unused_int = 99
        allocate(unused_box)
        unused_box%label = "never"
    end subroutine sub_never_called

    subroutine sub_dealloc()
        character(len=:), allocatable, save :: s
        s = "temporary"
        if (s /= "temporary") error stop 12
        deallocate(s)
        if (allocated(s)) error stop 13
    end subroutine sub_dealloc

    subroutine sub_scalar_and_struct(step)
        integer, intent(in) :: step
        integer, allocatable, save :: n
        type(box_t), allocatable, save :: b
        if (step == 1) then
            if (allocated(n) .or. allocated(b)) error stop 14
            n = 42
            allocate(b)
            b%id = 7
            b%label = "box_label"
        else
            if (.not. allocated(n) .or. .not. allocated(b)) error stop 15
            if (n /= 42) error stop 16
            if (b%id /= 7 .or. b%label /= "box_label") error stop 17
        end if
    end subroutine sub_scalar_and_struct

end program detect_leaks_02
