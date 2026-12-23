module protected_stmt_01_m
    implicit none

    abstract interface
        integer function int_op_iface(x)
            integer, intent(in) :: x
        end function int_op_iface
    end interface

    ! Standalone PROTECTED before type definition and variable declarations
    protected :: obj_before, arr_before, dim_arr, alloc_arr, ptr_val, fn_ptr, msg
    protected c

    type :: box_t
        integer :: c = 0
        integer :: val = 0
    end type box_t

    integer :: a = 1, b = 2
    protected :: a, b

    integer :: c = 3

    integer :: arr_before(3) = [10, 20, 30]
    integer :: arr_after(3) = [40, 50, 60]
    protected arr_after

    dimension :: dim_arr(2)
    integer :: dim_arr

    type(box_t) :: obj_before = box_t(11, 22)
    type(box_t) :: obj_after = box_t(33, 44)
    protected :: obj_after

    integer, allocatable :: alloc_arr(:)
    integer, target :: target_a = 100, target_b = 200
    integer, pointer :: ptr_val => null()
    procedure(int_op_iface), pointer :: fn_ptr => null()
    character(len=8) :: msg = "init    "

contains

    integer function double_it(x) result(res)
        integer, intent(in) :: x
        res = 2 * x
    end function double_it

    subroutine init_and_update()
        a = 10
        b = 20
        c = 30
        arr_before = [1, 2, 3]
        arr_after = [4, 5, 6]
        dim_arr = [7, 8]
        obj_before%c = 101
        obj_before%val = 202
        obj_after%c = 303
        obj_after%val = 404
        allocate(alloc_arr(3))
        alloc_arr = [9, 10, 11]
        ptr_val => target_a
        ptr_val => target_b
        fn_ptr => double_it
        msg = "updated "
    end subroutine init_and_update

end module protected_stmt_01_m

module protected_stmt_01_reader_m
    use protected_stmt_01_m
    implicit none
contains
    integer function sum_from_other_module() result(s)
        s = a + b + c + sum(arr_before) + sum(arr_after) + sum(dim_arr) &
            + obj_before%val + obj_after%val + sum(alloc_arr) + ptr_val + fn_ptr(5)
    end function sum_from_other_module
end module protected_stmt_01_reader_m

program protected_stmt_01
    use protected_stmt_01_m
    use protected_stmt_01_reader_m
    implicit none

    type(box_t) :: local_box

    if (a /= 1 .or. b /= 2 .or. c /= 3) error stop 1
    if (any(arr_before /= [10, 20, 30])) error stop 2
    if (any(arr_after /= [40, 50, 60])) error stop 3
    if (obj_before%c /= 11 .or. obj_before%val /= 22) error stop 4
    if (obj_after%c /= 33 .or. obj_after%val /= 44) error stop 5
    if (trim(msg) /= "init") error stop 6

    ! Component `c` of `box_t` is unaffected by module-level `protected c`
    local_box = box_t(1, 2)
    local_box%c = 99
    if (local_box%c /= 99) error stop 7

    call init_and_update()

    if (a /= 10 .or. b /= 20 .or. c /= 30) error stop 8
    if (any(arr_before /= [1, 2, 3])) error stop 9
    if (any(arr_after /= [4, 5, 6])) error stop 10
    if (any(dim_arr /= [7, 8])) error stop 11
    if (obj_before%c /= 101 .or. obj_before%val /= 202) error stop 12
    if (obj_after%c /= 303 .or. obj_after%val /= 404) error stop 13
    if (.not. allocated(alloc_arr)) error stop 14
    if (any(alloc_arr /= [9, 10, 11])) error stop 15
    if (.not. associated(ptr_val)) error stop 16
    if (ptr_val /= 200) error stop 17
    if (.not. associated(fn_ptr)) error stop 18
    if (fn_ptr(21) /= 42) error stop 19
    if (trim(msg) /= "updated") error stop 20
    if (sum_from_other_module() /= 10 + 20 + 30 + 6 + 15 + 15 + 202 + 404 + 30 + 200 + 10) error stop 21

    print *, "ok"
end program protected_stmt_01
