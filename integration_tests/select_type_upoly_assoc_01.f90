program select_type_upoly_assoc_01
    use iso_fortran_env, only: int32, real64
    implicit none

    type :: box_t
        class(*), allocatable :: data
    end type box_t

    type(box_t), target :: b
    type(box_t), target :: boxes(2)
    integer(int32), target :: a, c
    class(*), pointer :: p, q
    integer(int32) :: i, total

    ! 1. Pointer selector: read, write-through, and F2018 11.1.3.3 reassociation
    a = 10_int32
    c = 99_int32
    p => a
    select type (d => p)
    type is (integer(int32))
        if (d /= 10_int32) error stop 1
        d = 20_int32
        p => c
        ! Reassociating p must not change d (still associated with a)
        if (d /= 20_int32) error stop 2
        call inc_int(d)
        if (d /= 21_int32) error stop 3
    class default
        error stop 4
    end select
    if (a /= 21_int32) error stop 5
    select type (p)
    type is (integer(int32))
        if (p /= 99_int32) error stop 6
    class default
        error stop 7
    end select

    ! 2. Allocatable struct-member selector inside a loop: read and write-through
    allocate(b%data, source=1_int32)
    total = 0_int32
    do i = 1, 5
        select type (d => b%data)
        type is (integer(int32))
            total = total + d
            d = d + 1_int32
        class default
            error stop 8
        end select
    end do
    if (total /= 15_int32) error stop 9

    ! 2b. Array-element member selector (falls back cleanly from Association)
    allocate(boxes(1)%data, source=7_int32)
    select type (d => boxes(1)%data)
    type is (integer(int32))
        if (d /= 7_int32) error stop 13
    class default
        error stop 14
    end select

    ! 3. intent(in) class(*) dummy selector with multiple intrinsic guards
    call check_readonly(42_int32, 1)
    call check_readonly(3.5_real64, 2)
    call check_readonly(.true., 3)
    call check_readonly('hello', 4)

    ! 4. Nested SELECT TYPE on polymorphic selectors
    p => b%data
    q => a
    select type (d1 => p)
    type is (integer(int32))
        select type (d2 => q)
        type is (integer(int32))
            if (d1 /= 6_int32 .or. d2 /= 21_int32) error stop 10
        class default
            error stop 11
        end select
    class default
        error stop 12
    end select

    print *, "ok"

contains

    subroutine inc_int(x)
        integer(int32), intent(inout) :: x
        x = x + 1_int32
    end subroutine inc_int

    subroutine check_readonly(val, expect_tag)
        class(*), intent(in) :: val
        integer(int32), intent(in) :: expect_tag
        select type (d => val)
        type is (integer(int32))
            if (expect_tag /= 1 .or. d /= 42_int32) error stop 20
        type is (real(real64))
            if (expect_tag /= 2 .or. abs(d - 3.5_real64) > 1.0e-12_real64) error stop 21
        type is (logical)
            if (expect_tag /= 3 .or. .not. d) error stop 22
        type is (character(*))
            if (expect_tag /= 4 .or. d /= 'hello') error stop 23
        class default
            error stop 24
        end select
    end subroutine check_readonly

end program select_type_upoly_assoc_01
