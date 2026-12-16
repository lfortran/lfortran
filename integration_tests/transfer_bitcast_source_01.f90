module transfer_bitcast_source_01_mod
    use iso_c_binding, only: c_ptr, c_loc, c_intptr_t
    implicit none

    type :: pt_t
        integer :: n
    end type

    type :: cptr_holder_t
        type(c_ptr) :: cp
        type(c_ptr), allocatable :: acp
    end type

contains

    subroutine from_alloc_dummy(abuf, h)
        integer, allocatable, intent(in) :: abuf(:)
        type(pt_t), intent(out) :: h
        h = transfer(abuf, h)
    end subroutine

    subroutine from_local_alloc(val, h)
        integer, intent(in) :: val
        type(pt_t), intent(out) :: h
        integer, allocatable :: abuf(:)
        allocate(abuf(2))
        abuf = [val, val + 1]
        h = transfer(abuf, h)
    end subroutine

    subroutine decode_assumed_char(s)
        character(*), intent(out) :: s
        integer(1), allocatable :: b(:)
        allocate(b(2))
        b = [104_1, 105_1]
        s = transfer(b, s)
    end subroutine

    subroutine outer_deserialize(buf, out_str)
        integer, intent(in) :: buf(:)
        character(:), allocatable, intent(out) :: out_str
        call deserialize_string(buf, out_str)
    contains
        subroutine deserialize_string(buffer, str)
            integer, intent(in) :: buffer(:)
            character(len=:), allocatable :: str
            integer :: buf_size, str_len
            buf_size = buffer(1)
            str_len = buffer(2)
            allocate(character(str_len) :: str)
            str = transfer(buffer(3:buf_size), str)
        end subroutine
    end subroutine

end module

program transfer_bitcast_source_01
    use transfer_bitcast_source_01_mod
    implicit none

    integer, target :: buf(4)
    integer, allocatable :: abuf(:)
    integer, allocatable :: ascal
    integer, pointer :: pbuf(:)
    integer, target :: tgt
    integer, pointer :: pscal
    type(pt_t) :: h
    type(c_ptr), target :: cp
    type(c_ptr), allocatable :: acp
    type(c_ptr), pointer :: pcp
    type(cptr_holder_t) :: ch
    integer(c_intptr_t) :: i0, i1, i2, i3, i4, i5
    character(8) :: s
    character(:), allocatable :: res

    ! 1. Array section source -> derived-type scalar mold
    buf = [7, 9, 11, 13]
    h = transfer(buf(1:1), h)
    if (h%n /= 7) error stop 1
    h = transfer(buf(2:2), h)
    if (h%n /= 9) error stop 2

    ! 2. Allocatable array source -> derived-type scalar mold
    allocate(abuf(2))
    abuf = [8, 12]
    h = transfer(abuf, h)
    if (h%n /= 8) error stop 3

    call from_alloc_dummy(abuf, h)
    if (h%n /= 8) error stop 4

    call from_local_alloc(42, h)
    if (h%n /= 42) error stop 5

    ! 3. Allocatable scalar source -> derived-type scalar mold
    allocate(ascal)
    ascal = 99
    h = transfer(ascal, h)
    if (h%n /= 99) error stop 6

    ! 4. Allocatable integer(1) array source -> assumed-length character mold
    s = '        '
    call decode_assumed_char(s)
    if (s(1:2) /= 'hi') error stop 7

    ! 5. Integer array section source -> deferred-length character mold in internal sub
    buf(1) = 4
    buf(2) = 8
    buf(3:4) = transfer('abcdefgh', [1])
    call outer_deserialize(buf, res)
    if (res /= 'abcdefgh') error stop 8

    ! 6. Pointer array and pointer scalar sources -> derived-type scalar mold
    buf = [7, 9, 11, 13]
    pbuf => buf(2:4)
    h = transfer(pbuf, h)
    if (h%n /= 9) error stop 9

    tgt = 55
    pscal => tgt
    h = transfer(pscal, h)
    if (h%n /= 55) error stop 10

    ! 7. Plain, allocatable, pointer, and struct-member c_ptr sources
    cp = c_loc(tgt)
    allocate(acp)
    acp = cp
    pcp => cp
    ch%cp = cp
    allocate(ch%acp)
    ch%acp = cp

    i0 = transfer(c_loc(tgt), i0)
    i1 = transfer(cp, i1)
    i2 = transfer(acp, i2)
    i3 = transfer(pcp, i3)
    i4 = transfer(ch%cp, i4)
    i5 = transfer(ch%acp, i5)
    if (i1 /= i0) error stop 11
    if (i2 /= i0) error stop 12
    if (i3 /= i0) error stop 13
    if (i4 /= i0) error stop 14
    if (i5 /= i0) error stop 15
    deallocate(acp)
    deallocate(ch%acp)

    print *, "ok"
end program
