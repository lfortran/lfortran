! Storage passed between numeric and derived types, and the address of a
! procedure in a numeric array, with argument mismatches allowed
module implicit_argument_casting_storage_01_mod
    implicit none
    type :: header
        sequence
        integer :: n, m
        real :: x
    end type
end module

program implicit_argument_casting_storage_01
    use implicit_argument_casting_storage_01_mod
    implicit none
    type(header) :: h
    integer :: mem(6)
    integer :: total
    integer(1) :: bytes(4)
    mem = 0
    h = header(4, 5, 2.5)
    ! an element of a work array for a derived type
    call iact_copy(h, mem(3), .true., "abc")
    if (any(mem /= [0, 0, 7, 5, transfer(2.5, 1), 0])) error stop 1
    ! a derived type for an array of integers
    call iact_sum(h, 2, total)
    if (total /= 9) error stop 2
    call iact_copy(h, h, .true., "")
    if (h%n /= 4) error stop 3
    ! the storage at the address of a procedure for a dummy procedure
    call iact_address(bytes, total)
    if (total /= 42) error stop 4
    print *, mem(3:4), total
end program

subroutine iact_copy(from, to, flag, s)
    use implicit_argument_casting_storage_01_mod
    implicit none
    type(header), intent(in) :: from
    type(header), intent(inout) :: to
    logical, intent(in) :: flag
    character(*), intent(in) :: s
    if (flag) to = from
    to%n = to%n + len(s)
end subroutine

subroutine iact_sum(k, n, total)
    implicit none
    integer, intent(in) :: n, k(n)
    integer, intent(out) :: total
    total = sum(k)
end subroutine

subroutine iact_address(bytes, k)
    implicit none
    integer(1), intent(in) :: bytes(*)
    integer, intent(out) :: k
    external :: iact_answer
    integer(8) :: n
    n = loc(iact_answer) - loc(bytes) + 1
    call iact_invoke(bytes(n), k)
end subroutine

subroutine iact_invoke(proc, k)
    implicit none
    external :: proc
    integer, intent(out) :: k
    call proc(k)
end subroutine

subroutine iact_answer(k)
    implicit none
    integer, intent(out) :: k
    k = 42
end subroutine
