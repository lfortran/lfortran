! With --implicit-arg-casting, storage of another type may be passed to TARGET,
! VOLATILE and ASYNCHRONOUS dummies: like other dummies they get an address.
! GFortran rejects such calls, because these dummies require an explicit interface.
program implicit_argument_casting_storage_03
    implicit none
    type :: pair
        sequence
        integer :: first, second
    end type
    real(8) :: work(3)
    integer :: bits(6)
    type(pair) :: p
    equivalence (work, bits)
    bits = [11, 12, 13, 14, 15, 16]
    call swap_ends(work)
    if (any(bits /= [14, 12, 13, 11, 15, 16])) error stop 1
    call count_up(work(2))
    if (any(bits /= [14, 12, 14, 11, 15, 16])) error stop 2
    call count_down(work(3), 2)
    if (any(bits /= [14, 12, 14, 11, 14, 15])) error stop 3
    p%first = 5
    p%second = 6
    call count_up(p)
    if (p%first /= 6 .or. p%second /= 6) error stop 4
    print *, bits
end program

subroutine swap_ends(k)
    integer, target :: k(4)
    integer, pointer :: a, b
    integer :: t
    a => k(1)
    b => k(4)
    t = a
    a = b
    b = t
end subroutine

subroutine count_up(k)
    integer, volatile :: k(2)
    k(1) = k(1) + 1
end subroutine

subroutine count_down(k, n)
    integer :: n
    integer, asynchronous :: k(n)
    k = k - 1
end subroutine
