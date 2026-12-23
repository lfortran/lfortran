module m_transfer_59
    implicit none

    type :: inner_t
        integer, dimension(:), pointer :: ipiv => null()
    end type inner_t

    type :: my_t
        integer :: a
        real(8) :: b
        integer, pointer :: sp => null()
        integer, pointer :: p(:) => null()
        type(inner_t) :: root
        type(inner_t) :: items(2)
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

    subroutine step1_unassociated(enc)
        character(len=1), dimension(:), pointer :: enc
        type(my_t) :: x
        x%a = 11
        x%b = 1.25d0
        nullify(x%sp)
        nullify(x%p)
        nullify(x%root%ipiv)
        nullify(x%items(1)%ipiv)
        nullify(x%items(2)%ipiv)
        call encode_ptr(enc, x)
    end subroutine step1_unassociated

    subroutine step1_associated(enc, target_arr)
        character(len=1), dimension(:), pointer :: enc
        integer, target, intent(inout) :: target_arr(:)
        type(my_t) :: x
        x%a = 22
        x%b = 2.75d0
        nullify(x%sp)
        x%p => target_arr
        allocate(x%root%ipiv(3))
        x%root%ipiv = [100, 200, 300]
        nullify(x%items(1)%ipiv)
        x%items(2)%ipiv => target_arr
        call encode_ptr(enc, x)
    end subroutine step1_associated

    subroutine clobber_stack()
        integer :: big(256)
        big = 1
        if (big(1) == 999) print *, big(1)
    end subroutine clobber_stack

    subroutine step2_unassociated(enc)
        character(len=1), dimension(:), pointer :: enc
        type(my_t) :: y
        call decode_ptr(enc, y)
        if (y%a /= 11 .or. y%b /= 1.25d0) error stop 30
        if (associated(y%sp)) error stop 31
        if (associated(y%p)) error stop 32
        if (associated(y%root%ipiv)) error stop 33
        if (associated(y%items(1)%ipiv)) error stop 34
        if (associated(y%items(2)%ipiv)) error stop 35
    end subroutine step2_unassociated

    subroutine step2_associated(enc, target_arr)
        character(len=1), dimension(:), pointer :: enc
        integer, target, intent(inout) :: target_arr(:)
        type(my_t) :: y
        call decode_ptr(enc, y)
        if (y%a /= 22 .or. y%b /= 2.75d0) error stop 40
        if (associated(y%sp)) error stop 41
        if (.not. associated(y%p)) error stop 42
        if (size(y%p) /= size(target_arr)) error stop 43
        if (any(y%p /= target_arr)) error stop 44
        if (.not. associated(y%root%ipiv)) error stop 45
        if (size(y%root%ipiv) /= 3) error stop 46
        if (any(y%root%ipiv /= [100, 200, 300])) error stop 47
        if (associated(y%items(1)%ipiv)) error stop 48
        if (.not. associated(y%items(2)%ipiv)) error stop 49
        if (any(y%items(2)%ipiv /= target_arr)) error stop 50
        y%p(1) = -7
        if (target_arr(1) /= -7) error stop 51
        deallocate(y%root%ipiv)
        nullify(y%root%ipiv)
    end subroutine step2_associated

end module m_transfer_59

program transfer_59
    use m_transfer_59
    implicit none

    character(len=1), dimension(:), pointer :: enc => null()
    character(len=1), allocatable :: enc_alloc(:)
    character(len=1) :: a_bytes(4)
    character(len=1) :: short_buf(4)
    integer, target :: arr(3), s_target
    integer, allocatable :: heap_clobber1(:), heap_clobber2(:), heap_clobber3(:)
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

    ! 6. Cross-call round-trip (local struct finalized before decode) with stack + heap clobber:
    !    unassociated direct and nested pointer components
    call step1_unassociated(enc)
    call clobber_stack()
    allocate(heap_clobber1(16), heap_clobber2(16), heap_clobber3(16))
    heap_clobber1 = 1
    heap_clobber2 = 1
    heap_clobber3 = 1
    call step2_unassociated(enc)
    deallocate(heap_clobber1, heap_clobber2, heap_clobber3)

    ! 7. Cross-call round-trip (local struct finalized before decode) with stack + heap clobber:
    !    associated direct, nested, and fixed-array-of-struct pointer components
    arr = [10, 20, 30]
    call step1_associated(enc, arr)
    call clobber_stack()
    allocate(heap_clobber1(16), heap_clobber2(16), heap_clobber3(16))
    heap_clobber1 = 1
    heap_clobber2 = 1
    heap_clobber3 = 1
    call step2_associated(enc, arr)
    deallocate(heap_clobber1, heap_clobber2, heap_clobber3)

    print *, "ok"
end program transfer_59
