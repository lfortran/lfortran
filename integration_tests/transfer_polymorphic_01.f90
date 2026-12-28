program transfer_polymorphic_01
    use iso_fortran_env, only: int8, int32, int64, real32, real64
    implicit none

    type :: base_t
        integer(int32) :: a = 0
    end type

    type, extends(base_t) :: derived_t
        integer(int32) :: b = 0
    end type

    integer(int8), allocatable :: bytes(:)
    integer(int8), allocatable :: b1(:), b2(:)
    class(*), allocatable :: upoly
    class(base_t), allocatable :: poly
    integer(int32) :: i_back
    real(real32) :: r_back

    ! 1. class(*) holding integer(int32): distinct values must produce distinct bytes
    b1 = to_bytes(3_int32)
    b2 = to_bytes(34_int32)
    if (size(b1) /= 4) error stop 1
    if (size(b2) /= 4) error stop 2
    if (all(b1 == b2)) error stop 3
    i_back = transfer(b1, 0_int32)
    if (i_back /= 3_int32) error stop 4
    i_back = transfer(b2, 0_int32)
    if (i_back /= 34_int32) error stop 5

    ! 2. class(*) holding integer(int64)
    bytes = to_bytes(1234567890123_int64)
    if (size(bytes) /= 8) error stop 6
    if (transfer(bytes, 0_int64) /= 1234567890123_int64) error stop 7

    ! 3. class(*) holding real(real32) and real(real64)
    bytes = to_bytes(1.5_real32)
    if (size(bytes) /= 4) error stop 8
    r_back = transfer(bytes, 0.0_real32)
    if (r_back /= 1.5_real32) error stop 9

    bytes = to_bytes(2.25_real64)
    if (size(bytes) /= 8) error stop 10
    if (transfer(bytes, 0.0_real64) /= 2.25_real64) error stop 11

    ! 4. class(*) holding character directly (without select type)
    bytes = to_bytes("abc")
    if (size(bytes) /= 3) error stop 12
    if (bytes(1) /= int(iachar('a'), int8) .or. &
        bytes(2) /= int(iachar('b'), int8) .or. &
        bytes(3) /= int(iachar('c'), int8)) error stop 13

    ! 5. class(*) holding derived type
    bytes = to_bytes(derived_t(a=11_int32, b=22_int32))
    if (size(bytes) /= 8) error stop 14
    if (transfer(bytes(1:4), 0_int32) /= 11_int32) error stop 15
    if (transfer(bytes(5:8), 0_int32) /= 22_int32) error stop 16

    ! 6. class(*), allocatable variable
    allocate(upoly, source=42_int32)
    if (storage_size(upoly) /= 32) error stop 17
    bytes = transfer(upoly, bytes)
    if (size(bytes) /= 4) error stop 18
    if (transfer(bytes, 0_int32) /= 42_int32) error stop 19

    ! 7. class(base_t) holding extended derived_t
    allocate(poly, source=derived_t(a=7_int32, b=9_int32))
    if (storage_size(poly) /= 64) error stop 20
    bytes = class_to_bytes(poly)
    if (size(bytes) /= 8) error stop 21
    if (transfer(bytes(1:4), 0_int32) /= 7_int32) error stop 22
    if (transfer(bytes(5:8), 0_int32) /= 9_int32) error stop 23

    ! 8. scalar mold transfer from class(*)
    if (to_int32(99_int32) /= 99_int32) error stop 24

    ! 9. storage_size on class(*) dummy
    if (get_storage_size(3_int32) /= 32) error stop 25
    if (get_storage_size(3_int64) /= 64) error stop 26
    if (get_storage_size("hello") /= 40) error stop 27
    if (get_storage_size(derived_t(1, 2)) /= 64) error stop 28

    print *, "ok"

contains

    function to_bytes(key) result(res)
        class(*), intent(in) :: key
        integer(int8), allocatable :: res(:)
        res = transfer(key, res)
    end function

    function class_to_bytes(obj) result(res)
        class(base_t), intent(in) :: obj
        integer(int8), allocatable :: res(:)
        res = transfer(obj, res)
    end function

    function to_int32(key) result(res)
        class(*), intent(in) :: key
        integer(int32) :: res
        res = transfer(key, 0_int32)
    end function

    integer function get_storage_size(key)
        class(*), intent(in) :: key
        get_storage_size = storage_size(key)
    end function

end program
