! TRANSFER with a character array as SOURCE and a SIZE (#17267)
module transfer_char_size_01_mod
    implicit none
    type :: box
        character(4), allocatable :: words(:)
        character(4) :: fixed(3)
    end type
contains
    subroutine from_assumed_size(bytes, n)
        character, intent(in) :: bytes(*)
        integer, intent(in) :: n
        real(4) :: x(n)
        x(1:n) = transfer(bytes(1:4*n), x, n)
        if (any(x /= [1.0, 2.0])) error stop 1
        x = 0
        x(1:1) = transfer(bytes(5:4*n), x, 1)
        if (x(1) /= 2.0) error stop 2
    end subroutine

    subroutine from_assumed_shape(words)
        character(*), intent(in) :: words(:)
        integer(4) :: k(2)
        k = transfer(words, 0, 2)
        if (any(k /= [transfer("efgh", 0), transfer("ijkl", 0)])) error stop 3
    end subroutine
end module

program transfer_char_size_01
    use transfer_char_size_01_mod
    implicit none
    character(4) :: words(3)
    character(4), allocatable :: heap(:)
    character :: bytes(8)
    integer(4) :: k(2), first
    integer(8) :: long(1)
    integer, allocatable :: a(:)
    type(box) :: b
    integer :: n

    n = 2
    words = ["abcd", "efgh", "ijkl"]
    k = transfer(words, 0, n)
    first = transfer("abcd", 0)
    if (k(1) /= first) error stop 4
    if (k(2) /= transfer("efgh", 0)) error stop 5
    k = 0
    k = transfer(words(2:3), k, 2)
    if (k(1) /= transfer("efgh", 0)) error stop 6
    if (k(2) /= transfer("ijkl", 0)) error stop 7
    long = transfer(words, long, 1)
    if (long(1) /= transfer("abcdefgh", long(1))) error stop 8

    allocate(heap(0:2), a(3))
    heap = words
    a = transfer(heap, 0, 3)
    if (any(a /= transfer("abcdefghijkl", [0]))) error stop 9

    allocate(b%words(3))
    b%words = words
    b%fixed = words
    k = transfer(b%words, 0, 2)
    if (k(1) /= first .or. k(2) /= transfer("efgh", 0)) error stop 10
    k = 0
    k = transfer(b%fixed, 0, n)
    if (k(1) /= first .or. k(2) /= transfer("efgh", 0)) error stop 11

    call from_assumed_shape(words(2:3))
    bytes = transfer([1.0, 2.0], bytes)
    call from_assumed_size(bytes, 2)
    print *, k, a, long
end program
