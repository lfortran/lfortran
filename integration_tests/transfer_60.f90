module transfer_60_mod
    use iso_fortran_env, only: int8, int16, int32, int64, real32, real64
    implicit none
contains
    function as_int8(s, n) result(val)
        character(:), pointer, intent(in) :: s
        integer, intent(in) :: n
        integer(int8) :: val(n)
        val = transfer(s, mold=0_int8, size=n)
    end function

    function as_int16(s, n) result(val)
        character(:), pointer, intent(in) :: s
        integer, intent(in) :: n
        integer(int16) :: val(n)
        val = transfer(s, mold=0_int16, size=n)
    end function

    function as_int32(s, n) result(val)
        character(:), pointer, intent(in) :: s
        integer, intent(in) :: n
        integer(int32) :: val(n)
        val = transfer(s, mold=0_int32, size=n)
    end function

    function as_int64(s, n) result(val)
        character(:), pointer, intent(in) :: s
        integer, intent(in) :: n
        integer(int64) :: val(n)
        val = transfer(s, mold=0_int64, size=n)
    end function

    function as_real32(s, n) result(val)
        character(:), pointer, intent(in) :: s
        integer, intent(in) :: n
        real(real32) :: val(n)
        val = transfer(s, mold=0.0_real32, size=n)
    end function

    function as_real64(s, n) result(val)
        character(:), pointer, intent(in) :: s
        integer, intent(in) :: n
        real(real64) :: val(n)
        val = transfer(s, mold=0.0_real64, size=n)
    end function

    function as_logical(s, n) result(val)
        character(:), pointer, intent(in) :: s
        integer, intent(in) :: n
        logical :: val(n)
        val = transfer(s, mold=.false., size=n)
    end function
end module

program transfer_60
    use iso_fortran_env, only: int8, int16, int32, int64, real32, real64
    use transfer_60_mod
    implicit none
    character(:), pointer :: buf
    integer(int8) :: i8(4)
    integer(int16) :: i16(2), i16_fixed(2)
    integer(int32) :: i32(2)
    integer(int32), allocatable :: i32_alloc(:)
    integer(int64) :: i64(2)
    real(real32) :: r32(2)
    real(real64) :: r64(2)
    logical :: lg(2)

    allocate(character(4) :: buf)
    buf = transfer([1_int8, -2_int8, 3_int8, -4_int8], buf)
    i8 = as_int8(buf, 4)
    if (any(i8 /= [1_int8, -2_int8, 3_int8, -4_int8])) error stop 1
    deallocate(buf)

    allocate(character(4) :: buf)
    buf = transfer([10_int16, -20_int16], buf)
    i16 = as_int16(buf, 2)
    if (any(i16 /= [10_int16, -20_int16])) error stop 2
    i16_fixed = transfer(buf, mold=0_int16, size=2)
    if (any(i16_fixed /= [10_int16, -20_int16])) error stop 3
    deallocate(buf)

    allocate(character(8) :: buf)
    buf = transfer([100_int32, -200_int32], buf)
    i32 = as_int32(buf, 2)
    if (any(i32 /= [100_int32, -200_int32])) error stop 4
    allocate(i32_alloc(2))
    i32_alloc = transfer(buf, mold=0_int32, size=2)
    if (any(i32_alloc /= [100_int32, -200_int32])) error stop 5
    if (sum(transfer(buf, mold=0_int32, size=2)) /= -100_int32) error stop 6
    deallocate(i32_alloc)
    deallocate(buf)

    allocate(character(16) :: buf)
    buf = transfer([1000_int64, -2000_int64], buf)
    i64 = as_int64(buf, 2)
    if (any(i64 /= [1000_int64, -2000_int64])) error stop 7
    deallocate(buf)

    allocate(character(8) :: buf)
    buf = transfer([1.5_real32, -2.5_real32], buf)
    r32 = as_real32(buf, 2)
    if (any(r32 /= [1.5_real32, -2.5_real32])) error stop 8
    deallocate(buf)

    allocate(character(16) :: buf)
    buf = transfer([1.25_real64, -2.75_real64], buf)
    r64 = as_real64(buf, 2)
    if (any(r64 /= [1.25_real64, -2.75_real64])) error stop 9
    deallocate(buf)

    allocate(character(8) :: buf)
    buf = transfer([.true., .false.], buf)
    lg = as_logical(buf, 2)
    if (lg(1) .neqv. .true.) error stop 10
    if (lg(2) .neqv. .false.) error stop 11
    deallocate(buf)

    print *, "ok"
end program
