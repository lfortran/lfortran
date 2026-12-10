program intrinsics_transfer_partial_01
    use iso_fortran_env, only: int64
    implicit none

    ! 1. Literal string whose length (6) is not a multiple of integer(4) (4)
    block
        integer :: a(2)
        character(6) :: out6
        a = transfer('origin', [1])
        out6 = transfer(a, out6)
        if (out6 /= 'origin') error stop 1
    end block

    ! 2. Assumed-length strings of various lengths with integer(4) mold
    call check_roundtrip_i4('a')
    call check_roundtrip_i4('ab')
    call check_roundtrip_i4('abc')
    call check_roundtrip_i4('abcd')
    call check_roundtrip_i4('abcde')
    call check_roundtrip_i4('origin')
    call check_roundtrip_i4('abcdefg')

    ! 3. Non-multiple-of-8 lengths with integer(8) mold
    call check_roundtrip_i8('x')
    call check_roundtrip_i8('origin')
    call check_roundtrip_i8('12345678')
    call check_roundtrip_i8('0123456789')

    ! 4. Runtime deferred-length allocatable string
    block
        character(:), allocatable :: s, out_s
        integer :: buf(2)
        s = 'origin'
        buf = transfer(s, [1])
        allocate(character(len=len(s)) :: out_s)
        out_s = transfer(buf, out_s)
        if (out_s /= 'origin') error stop 2
    end block

    ! 5. Explicit SIZE larger than needed (full + partial + trailing element)
    block
        integer :: a(3), b(2)
        character(6) :: out6
        a = transfer('origin', [1], size=3)
        b = a(1:2)
        out6 = transfer(b, out6)
        if (out6 /= 'origin') error stop 3
    end block

    ! 6. Character array mold with partial last element
    block
        character(4) :: c(2)
        c = transfer('origin', ['abcd'])
        if (c(1) /= 'orig') error stop 4
        if (c(2)(1:2) /= 'in') error stop 5
    end block

    ! 7. Empty runtime string with explicit size (must not read out of bounds)
    block
        character(:), allocatable :: empty_s
        integer :: a(1)
        empty_s = ''
        a = 0
        a = transfer(empty_s, [1], size=1)
        if (size(a) /= 1) error stop 6
    end block

    print *, "ok"
contains
    subroutine check_roundtrip_i4(s)
        character(*), intent(in) :: s
        integer :: buf((len(s) + 3) / 4)
        character(len=len(s)) :: out_s
        buf = transfer(s, [1])
        out_s = transfer(buf, out_s)
        if (out_s /= s) error stop 10
    end subroutine

    subroutine check_roundtrip_i8(s)
        character(*), intent(in) :: s
        integer(int64) :: buf((len(s) + 7) / 8)
        character(len=len(s)) :: out_s
        buf = transfer(s, [1_int64])
        out_s = transfer(buf, out_s)
        if (out_s /= s) error stop 20
    end subroutine
end program
