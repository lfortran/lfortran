module m_transfer_59
    implicit none

    type :: my_t
        integer :: a
        real(8) :: b
        integer, pointer :: sp => null()
        integer, pointer :: p(:) => null()
    end type my_t

contains

    subroutine encode_ptr(enc, x)
        character(len=1), dimension(:), pointer :: enc
        type(my_t), intent(in) :: x
        character(len=1) :: char_array(1)
        integer :: n
        n = size(transfer(x, char_array))
        allocate(enc(n))
        enc = transfer(x, char_array)
    end subroutine encode_ptr

    subroutine decode_ptr(enc, x)
        character(len=1), dimension(:), pointer :: enc
        type(my_t), intent(inout) :: x
        x = transfer(enc, x)
        deallocate(enc)
        nullify(enc)
    end subroutine decode_ptr

    subroutine encode_alloc(enc, x)
        character(len=1), allocatable, intent(out) :: enc(:)
        type(my_t), intent(in) :: x
        character(len=1) :: char_array(1)
        integer :: n
        n = size(transfer(x, char_array))
        allocate(enc(n))
        enc = transfer(x, char_array)
    end subroutine encode_alloc

    subroutine decode_alloc(enc, x)
        character(len=1), allocatable, intent(inout) :: enc(:)
        type(my_t), intent(inout) :: x
        x = transfer(enc, x)
        deallocate(enc)
    end subroutine decode_alloc

end module m_transfer_59

program transfer_59
    use m_transfer_59
    implicit none

    character(len=1), dimension(:), pointer :: enc => null()
    character(len=1), allocatable :: enc_alloc(:)
    character(len=1) :: a_bytes(4)
    character(len=1) :: short_buf(4)
    integer, target :: arr(3), s_target
    type(my_t) :: x, y, z

    ! 1. Round-trip with character pointer buffer and unassociated pointer components
    x%a = 42
    x%b = 3.5d0
    x%sp => null()
    x%p => null()
    call encode_ptr(enc, x)
    a_bytes = transfer(42, a_bytes)
    if (size(enc) < 16) error stop 1
    if (any(enc(1:4) /= a_bytes)) error stop 2
    call decode_ptr(enc, y)
    if (associated(enc)) error stop 3
    if (y%a /= 42 .or. y%b /= 3.5d0) error stop 4
    if (associated(y%sp)) error stop 5
    if (associated(y%p)) error stop 6

    ! 2. Round-trip with associated scalar and array pointer components
    s_target = 77
    arr = [10, 20, 30]
    x%a = -123
    x%b = -2.25d0
    x%sp => s_target
    x%p => arr
    call encode_ptr(enc, x)
    call decode_ptr(enc, y)
    if (y%a /= -123 .or. y%b /= -2.25d0) error stop 7
    if (.not. associated(y%sp)) error stop 8
    if (y%sp /= 77) error stop 9
    if (.not. associated(y%p)) error stop 10
    if (size(y%p) /= 3) error stop 11
    if (any(y%p /= [10, 20, 30])) error stop 12
    y%p(2) = 99
    if (arr(2) /= 99) error stop 13

    ! 3. Round-trip with allocatable character buffer
    arr = [5, 6, 7]
    x%a = 1001
    x%b = 6.25d0
    x%sp => s_target
    x%p => arr
    call encode_alloc(enc_alloc, x)
    call decode_alloc(enc_alloc, z)
    if (allocated(enc_alloc)) error stop 14
    if (z%a /= 1001 .or. z%b /= 6.25d0) error stop 15
    if (.not. associated(z%sp) .or. z%sp /= 77) error stop 16
    if (.not. associated(z%p) .or. size(z%p) /= 3) error stop 17
    if (any(z%p /= [5, 6, 7])) error stop 18

    ! 4. Direct struct-to-struct transfer
    y = transfer(x, y)
    if (y%a /= 1001 .or. y%b /= 6.25d0) error stop 19
    if (.not. associated(y%p) .or. any(y%p /= [5, 6, 7])) error stop 20

    ! 5. Transfer from a short buffer (leading bytes defined; remainder processor-dependent)
    short_buf = transfer(555, short_buf)
    z = transfer(short_buf, z)
    if (z%a /= 555) error stop 21

    print *, "ok"
end program transfer_59
