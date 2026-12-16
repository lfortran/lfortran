program derived_types_array_section_member_01
implicit none
type :: sub_t
    integer(4), dimension(:), allocatable :: buf
    integer(4) :: z
end type sub_t
type :: big_t
    integer(4), dimension(:), allocatable :: a
    integer(4), dimension(2) :: b
    character(len=4, kind=1) :: s
    type(sub_t) :: sub
    integer(4) :: x
end type big_t
type(big_t), dimension(3) :: __libasr_created__array_item_
integer(4), dimension(:), allocatable :: __libasr_created__array_item_1
integer(4), dimension(:), allocatable :: __libasr_created__array_item_2
integer(4), dimension(:), pointer :: __libasr_created__array_section_
character(len=4, kind=1), dimension(:), pointer :: __libasr_created__array_section_1
integer(4), dimension(:), pointer :: __libasr_created__array_section_2
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_1
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_10
type(big_t), dimension(:, :), pointer :: __libasr_created__array_section_pointer_11
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_12
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_13
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_14
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_15
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_16
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_17
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_18
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_19
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_2
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_20
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_21
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_3
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_4
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_5
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_6
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_7
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_8
type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_9
integer(4), dimension(2) :: __libasr_created__assignment_value_
integer(4), dimension(2) :: __libasr_created__assignment_value_1
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any
logical(4), dimension(3) :: __libasr_created__intrinsic_array_function_Any1
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any10
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any11
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any12
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any13
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any14
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any15
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any16
logical(4) :: __libasr_created__intrinsic_array_function_Any17
logical(4) :: __libasr_created__intrinsic_array_function_Any18
logical(4) :: __libasr_created__intrinsic_array_function_Any19
logical(4), dimension(2) :: __libasr_created__intrinsic_array_function_Any2
logical(4) :: __libasr_created__intrinsic_array_function_Any20
logical(4) :: __libasr_created__intrinsic_array_function_Any21
logical(4) :: __libasr_created__intrinsic_array_function_Any22
logical(4) :: __libasr_created__intrinsic_array_function_Any23
logical(4) :: __libasr_created__intrinsic_array_function_Any24
logical(4) :: __libasr_created__intrinsic_array_function_Any25
logical(4) :: __libasr_created__intrinsic_array_function_Any26
logical(4) :: __libasr_created__intrinsic_array_function_Any27
logical(4) :: __libasr_created__intrinsic_array_function_Any28
logical(4) :: __libasr_created__intrinsic_array_function_Any29
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any3
logical(4) :: __libasr_created__intrinsic_array_function_Any30
logical(4) :: __libasr_created__intrinsic_array_function_Any31
logical(4) :: __libasr_created__intrinsic_array_function_Any32
logical(4) :: __libasr_created__intrinsic_array_function_Any33
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any4
logical(4), dimension(3) :: __libasr_created__intrinsic_array_function_Any5
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any6
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any7
logical(4), dimension(3) :: __libasr_created__intrinsic_array_function_Any8
logical(4), dimension(4) :: __libasr_created__intrinsic_array_function_Any9
integer(4), dimension(:), allocatable :: __libasr_created__intrinsic_array_function_MaxVal
integer(4), dimension(4) :: __libasr_created__struct_member_
integer(4), dimension(4) :: __libasr_created__struct_member_1
integer(4), dimension(:), allocatable :: __libasr_created__subroutine_call_check_arg
integer(4), dimension(3), parameter :: __libasr_created__subroutine_call_check_arg1 = [10, 20, 30]
type(big_t), dimension(:), pointer :: __libasr_created__subroutine_call_check_arg_section_
integer(4), dimension(4), parameter :: __libasr_created__subroutine_call_check_dummy = [10, 20, 30, 40]
type(big_t), dimension(:), pointer :: __libasr_created_assignment_target_section_
type(big_t), dimension(:), pointer :: __libasr_created_assignment_target_section_1
type(big_t), dimension(:), pointer :: __libasr_created_assignment_target_section_2
type(big_t), dimension(:), pointer :: __libasr_created_assignment_target_section_3
integer(4), dimension(4) :: __libasr_created_integer_binop_left_
integer(4), dimension(3) :: __libasr_created_integer_binop_left_1
integer(4), dimension(4) :: __libasr_created_integer_binop_left_2
integer(4), dimension(4) :: __libasr_created_integer_binop_right_
integer(4), dimension(4) :: __libasr_created_integer_compare_left_
integer(4), dimension(4) :: __libasr_created_integer_compare_left_1
integer(4), dimension(4) :: __libasr_created_integer_compare_left_2
integer(4), dimension(4) :: __libasr_created_integer_compare_left_3
integer(4), dimension(4) :: __libasr_created_integer_compare_left_4
integer(4), dimension(4) :: __libasr_created_integer_compare_left_5
integer(4), dimension(4) :: __libasr_created_integer_compare_left_6
integer(4), dimension(4) :: __libasr_created_integer_compare_left_7
integer(4), dimension(4) :: __libasr_created_integer_compare_left_8
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_ = [10, 20, 30, 40]
integer(4), dimension(3), parameter :: __libasr_created_integer_compare_right_1 = [10, 20, 30]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_10 = [11, 21, 41, 40]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_11 = [40, 41, 21, 11]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_12 = [13, 23, 43, 42]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_13 = [100, 100, 200, 400]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_14 = [400, 200, 100, 100]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_15 = [101, 101, 102, 104]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_16 = [104, 102, 101, 101]
integer(4), dimension(2), parameter :: __libasr_created_integer_compare_right_2 = [10, 30]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_3 = [100, 200, 300, 400]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_4 = [110, 220, 330, 440]
integer(4), dimension(3), parameter :: __libasr_created_integer_compare_right_5 = [101, 102, 103]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_6 = [5, 10, 15, 20]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_7 = [0, 20, 30, 40]
integer(4), dimension(3), parameter :: __libasr_created_integer_compare_right_8 = [40, 20, 10]
integer(4), dimension(4), parameter :: __libasr_created_integer_compare_right_9 = [10, 10, 20, 40]
type(big_t), dimension(4) :: arr
type(big_t), dimension(2, 3) :: arr2d
character(len=4, kind=1), dimension(3) :: cs
type(big_t), dimension(:), allocatable :: darr
integer(4) :: i
integer(4), dimension(3) :: idx
integer(4) :: j
integer(4) :: m
integer(4) :: n
integer(4), dimension(4) :: y
integer(4), dimension(2) :: y2
integer(4), dimension(2, 3) :: y2d
integer(4), dimension(3) :: y3
n = 3
do i = 1, 4
    arr(i)%x = i*10
    arr(i)%b = [i, i + 100]
    arr(i)%sub%z = i*100
    allocate(arr(i)%a(2))
    arr(i)%a = [i, -i]
end do
arr(1)%s = "abcd"
arr(2)%s = "efgh"
arr(3)%s = "ijkl"
arr(4)%s = "mnop"
__libasr_created__array_section_pointer_ => arr(lbound(arr, 1):ubound(arr, 1))
y(lbound(y, 1):ubound(y, 1)) = __libasr_created__array_section_pointer_%x
__libasr_created__intrinsic_array_function_Any = y /= __libasr_created_integer_compare_right_
__libasr_created__intrinsic_array_function_Any17 = Any(__libasr_created__intrinsic_array_function_Any)
if (__libasr_created__intrinsic_array_function_Any17) then
    error stop
end if
__libasr_created__array_section_pointer_1 => arr(1:n)
y3(lbound(y3, 1):ubound(y3, 1)) = __libasr_created__array_section_pointer_1%x
__libasr_created__intrinsic_array_function_Any1 = y3 /= __libasr_created_integer_compare_right_1
__libasr_created__intrinsic_array_function_Any18 = Any(__libasr_created__intrinsic_array_function_Any1)
if (__libasr_created__intrinsic_array_function_Any18) then
    error stop
end if
__libasr_created__array_section_pointer_2 => arr(1:n:2)
y2(lbound(y2, 1):ubound(y2, 1)) = __libasr_created__array_section_pointer_2%x
__libasr_created__intrinsic_array_function_Any2 = y2 /= __libasr_created_integer_compare_right_2
__libasr_created__intrinsic_array_function_Any19 = Any(__libasr_created__intrinsic_array_function_Any2)
if (__libasr_created__intrinsic_array_function_Any19) then
    error stop
end if
deallocate(__libasr_created__intrinsic_array_function_MaxVal)
__libasr_created__array_section_pointer_3 => arr(1:n)
allocate(__libasr_created__intrinsic_array_function_MaxVal(size(__libasr_created__array_section_pointer_3, 1)))
__libasr_created__array_section_pointer_4 => arr(1:n)
__libasr_created__intrinsic_array_function_MaxVal = __libasr_created__array_section_pointer_4%x
m = MaxVal(__libasr_created__intrinsic_array_function_MaxVal)
if (m /= 30) then
    error stop
end if
if (1*(0 > (n - 1 + 1)/1 ? 0 : (n - 1 + 1)/1) /= 3) then
    error stop
end if
__libasr_created__array_section_pointer_5 => arr(lbound(arr, 1):ubound(arr, 1))
y(lbound(y, 1):ubound(y, 1)) = __libasr_created__array_section_pointer_5%sub%z
__libasr_created__intrinsic_array_function_Any3 = y /= __libasr_created_integer_compare_right_3
__libasr_created__intrinsic_array_function_Any20 = Any(__libasr_created__intrinsic_array_function_Any3)
if (__libasr_created__intrinsic_array_function_Any20) then
    error stop
end if
__libasr_created__array_section_pointer_6 => arr(lbound(arr, 1):ubound(arr, 1))
__libasr_created_integer_binop_left_ = __libasr_created__array_section_pointer_6%x
__libasr_created__array_section_pointer_7 => arr(lbound(arr, 1):ubound(arr, 1))
__libasr_created_integer_binop_right_ = __libasr_created__array_section_pointer_7%sub%z
y(lbound(y, 1):ubound(y, 1)) = __libasr_created_integer_binop_left_ + __libasr_created_integer_binop_right_
__libasr_created__intrinsic_array_function_Any4 = y /= __libasr_created_integer_compare_right_4
__libasr_created__intrinsic_array_function_Any21 = Any(__libasr_created__intrinsic_array_function_Any4)
if (__libasr_created__intrinsic_array_function_Any21) then
    error stop
end if
__libasr_created__array_section_ => y3(lbound(y3, 1):ubound(y3, 1))
__libasr_created__array_section_pointer_8 => arr(1:n)
__libasr_created__array_section_ = __libasr_created__array_section_pointer_8%b(2)
__libasr_created__intrinsic_array_function_Any5 = y3 /= __libasr_created_integer_compare_right_5
__libasr_created__intrinsic_array_function_Any22 = Any(__libasr_created__intrinsic_array_function_Any5)
if (__libasr_created__intrinsic_array_function_Any22) then
    error stop
end if
__libasr_created__array_section_1 => cs(lbound(cs, 1):ubound(cs, 1))
__libasr_created__array_section_pointer_9 => arr(1:n)
__libasr_created__array_section_1 = __libasr_created__array_section_pointer_9%s
if (cs(1) /= "abcd" .or. cs(2) /= "efgh" .or. cs(3) /= "ijkl") then
    error stop
end if
__libasr_created__subroutine_call_check_arg_section_ => arr(1:n)
deallocate(__libasr_created__subroutine_call_check_arg)
allocate(__libasr_created__subroutine_call_check_arg(size(__libasr_created__subroutine_call_check_arg_section_, 1)))
__libasr_created__subroutine_call_check_arg = __libasr_created__subroutine_call_check_arg_section_%x
call check_arg(__libasr_created__subroutine_call_check_arg, __libasr_created__subroutine_call_check_arg1)
call check_dummy(arr, __libasr_created__subroutine_call_check_dummy)
allocate(darr(4))
do i = 1, 4
    darr(i)%x = i*5
end do
__libasr_created__array_section_pointer_10 => darr(lbound(darr, 1):ubound(darr, 1))
y(lbound(y, 1):ubound(y, 1)) = __libasr_created__array_section_pointer_10%x
__libasr_created__intrinsic_array_function_Any6 = y /= __libasr_created_integer_compare_right_6
__libasr_created__intrinsic_array_function_Any23 = Any(__libasr_created__intrinsic_array_function_Any6)
if (__libasr_created__intrinsic_array_function_Any23) then
    error stop
end if
deallocate(darr)
do j = 1, 3
    do i = 1, 2
        arr2d(i, j)%x = i*10 + j
    end do
end do
__libasr_created__array_section_pointer_11 => arr2d(lbound(arr2d, 1):ubound(arr2d, 1), lbound(arr2d, 2):ubound(arr2d, 2))
y2d(lbound(y2d, 1):ubound(y2d, 1), lbound(y2d, 2):ubound(y2d, 2)) = __libasr_created__array_section_pointer_11%x
if (y2d(1, 1) /= 11 .or. y2d(2, 1) /= 21 .or. y2d(1, 2) /= 12 .or. y2d(2, 2) /= 22 .or. y2d(1, 3) /= 13 .or. y2d(2,&
         3) /= 23) then
    error stop
end if
y(lbound(y, 1):ubound(y, 1)) = 0
__libasr_created__array_section_pointer_12 => arr(lbound(arr, 1):ubound(arr, 1))
__libasr_created_integer_compare_left_ = __libasr_created__array_section_pointer_12%x
__libasr_created__array_section_2 => y(lbound(y, 1):ubound(y, 1))
__libasr_created__array_section_pointer_13 => arr(lbound(arr, 1):ubound(arr, 1))
where (__libasr_created_integer_compare_left_ > 15)
    __libasr_created__array_section_2 = __libasr_created__array_section_pointer_13%x
end where
__libasr_created__intrinsic_array_function_Any7 = y /= __libasr_created_integer_compare_right_7
__libasr_created__intrinsic_array_function_Any24 = Any(__libasr_created__intrinsic_array_function_Any7)
if (__libasr_created__intrinsic_array_function_Any24) then
    error stop
end if
idx = [4, 2, 1]
__libasr_created__array_item_ = arr(idx)
y3(lbound(y3, 1):ubound(y3, 1)) = __libasr_created__array_item_%x
__libasr_created__intrinsic_array_function_Any8 = y3 /= __libasr_created_integer_compare_right_8
__libasr_created__intrinsic_array_function_Any25 = Any(__libasr_created__intrinsic_array_function_Any8)
if (__libasr_created__intrinsic_array_function_Any25) then
    error stop
end if
__libasr_created_assignment_target_section_ => arr(2:3)
__libasr_created__array_section_pointer_14 => arr(1:2)
__libasr_created__assignment_value_ = __libasr_created__array_section_pointer_14%x
__libasr_created_assignment_target_section_%x = __libasr_created__assignment_value_
__libasr_created_integer_compare_left_1 = arr%x
__libasr_created__intrinsic_array_function_Any9 = __libasr_created_integer_compare_left_1 /= __libasr_created_integer_co&
        mpare_right_9
__libasr_created__intrinsic_array_function_Any26 = Any(__libasr_created__intrinsic_array_function_Any9)
if (__libasr_created__intrinsic_array_function_Any26) then
    error stop
end if
__libasr_created_assignment_target_section_1 => arr(1:3)
__libasr_created__array_section_pointer_15 => arr(2:4)
__libasr_created_integer_binop_left_1 = __libasr_created__array_section_pointer_15%x
__libasr_created_assignment_target_section_1%x = __libasr_created_integer_binop_left_1 + 1
__libasr_created_integer_compare_left_2 = arr%x
__libasr_created__intrinsic_array_function_Any10 = __libasr_created_integer_compare_left_2 /= __libasr_created_integer_c&
        ompare_right_10
__libasr_created__intrinsic_array_function_Any27 = Any(__libasr_created__intrinsic_array_function_Any10)
if (__libasr_created__intrinsic_array_function_Any27) then
    error stop
end if
__libasr_created__array_section_pointer_16 => arr(4:1:-1)
__libasr_created__struct_member_ = __libasr_created__array_section_pointer_16%x
arr%x = __libasr_created__struct_member_
__libasr_created_integer_compare_left_3 = arr%x
__libasr_created__intrinsic_array_function_Any11 = __libasr_created_integer_compare_left_3 /= __libasr_created_integer_c&
        ompare_right_11
__libasr_created__intrinsic_array_function_Any28 = Any(__libasr_created__intrinsic_array_function_Any11)
if (__libasr_created__intrinsic_array_function_Any28) then
    error stop
end if
__libasr_created__array_section_pointer_17 => arr(4:1:-1)
__libasr_created_integer_binop_left_2 = __libasr_created__array_section_pointer_17%x
arr%x = __libasr_created_integer_binop_left_2 + 2
__libasr_created_integer_compare_left_4 = arr%x
__libasr_created__intrinsic_array_function_Any12 = __libasr_created_integer_compare_left_4 /= __libasr_created_integer_c&
        ompare_right_12
__libasr_created__intrinsic_array_function_Any29 = Any(__libasr_created__intrinsic_array_function_Any12)
if (__libasr_created__intrinsic_array_function_Any29) then
    error stop
end if
__libasr_created_assignment_target_section_2 => arr(2:3)
__libasr_created__array_section_pointer_18 => arr(1:2)
__libasr_created__assignment_value_1 = __libasr_created__array_section_pointer_18%sub%z
__libasr_created_assignment_target_section_2%sub%z = __libasr_created__assignment_value_1
__libasr_created_integer_compare_left_5 = arr%sub%z
__libasr_created__intrinsic_array_function_Any13 = __libasr_created_integer_compare_left_5 /= __libasr_created_integer_c&
        ompare_right_13
__libasr_created__intrinsic_array_function_Any30 = Any(__libasr_created__intrinsic_array_function_Any13)
if (__libasr_created__intrinsic_array_function_Any30) then
    error stop
end if
__libasr_created__array_section_pointer_19 => arr(4:1:-1)
__libasr_created__struct_member_1 = __libasr_created__array_section_pointer_19%sub%z
arr%sub%z = __libasr_created__struct_member_1
__libasr_created_integer_compare_left_6 = arr%sub%z
__libasr_created__intrinsic_array_function_Any14 = __libasr_created_integer_compare_left_6 /= __libasr_created_integer_c&
        ompare_right_14
__libasr_created__intrinsic_array_function_Any31 = Any(__libasr_created__intrinsic_array_function_Any14)
if (__libasr_created__intrinsic_array_function_Any31) then
    error stop
end if
__libasr_created_assignment_target_section_3 => arr(2:3)
__libasr_created__array_section_pointer_20 => arr(1:2)
deallocate(__libasr_created__array_item_1)
allocate(__libasr_created__array_item_1(size(__libasr_created__array_section_pointer_20, 1)))
__libasr_created__array_item_1 = __libasr_created__array_section_pointer_20%b(2)
__libasr_created_assignment_target_section_3%b(2) = __libasr_created__array_item_1
__libasr_created_integer_compare_left_7 = arr%b(2)
__libasr_created__intrinsic_array_function_Any15 = __libasr_created_integer_compare_left_7 /= __libasr_created_integer_c&
        ompare_right_15
__libasr_created__intrinsic_array_function_Any32 = Any(__libasr_created__intrinsic_array_function_Any15)
if (__libasr_created__intrinsic_array_function_Any32) then
    error stop
end if
__libasr_created__array_section_pointer_21 => arr(4:1:-1)
deallocate(__libasr_created__array_item_2)
allocate(__libasr_created__array_item_2(size(__libasr_created__array_section_pointer_21, 1)))
__libasr_created__array_item_2 = __libasr_created__array_section_pointer_21%b(2)
arr%b(2) = __libasr_created__array_item_2
__libasr_created_integer_compare_left_8 = arr%b(2)
__libasr_created__intrinsic_array_function_Any16 = __libasr_created_integer_compare_left_8 /= __libasr_created_integer_c&
        ompare_right_16
__libasr_created__intrinsic_array_function_Any33 = Any(__libasr_created__intrinsic_array_function_Any16)
if (__libasr_created__intrinsic_array_function_Any33) then
    error stop
end if
print *, "PASS"

contains

subroutine check_arg(v, expected)
    logical(4) :: __libasr_created__intrinsic_array_function_Any
    integer(4), dimension(:), intent(in) :: expected
    integer(4), dimension(:), intent(in) :: v
    __libasr_created__intrinsic_array_function_Any = Any(v /= expected)
    if (__libasr_created__intrinsic_array_function_Any) then
        error stop
    end if
end subroutine check_arg

subroutine check_dummy(a, expected)
    type(big_t), dimension(:), pointer :: __libasr_created__array_section_pointer_
    logical(4) :: __libasr_created__intrinsic_array_function_Any
    type(big_t), dimension(:), intent(in) :: a
    integer(4), dimension(:), intent(in) :: expected
    integer(4), dimension(size(a)) :: tmp
    __libasr_created__array_section_pointer_ => a(lbound(a, 1):ubound(a, 1))
    tmp(lbound(tmp, 1):ubound(tmp, 1)) = __libasr_created__array_section_pointer_%x
    __libasr_created__intrinsic_array_function_Any = Any(tmp /= expected)
    if (__libasr_created__intrinsic_array_function_Any) then
        error stop
    end if
end subroutine check_dummy

end program derived_types_array_section_member_01
