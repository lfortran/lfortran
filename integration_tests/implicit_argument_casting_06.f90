! With an implicit interface, a numeric actual argument may be passed to a
! character dummy argument of constant length, and an integer array to an array
! dummy argument of another integer kind. The dummy argument is associated with
! the storage of the actual argument: nothing is converted or copied.
program implicit_argument_casting_06
    implicit none
    integer(4) :: a(2, 2), found, total, half(6)
    integer(8) :: b(3), s
    real(8) :: r(2)

    a = reshape([transfer("wxyz", 1), transfer("abcd", 1), &
        transfer("mnop", 1), transfer("efgh", 1)], [2, 2])
    b = [transfer("12345678", 1_8), transfer("abcdefgh", 1_8), &
        transfer("ijklmnop", 1_8)]
    r = [transfer("realkey1", 1.0_8), transfer("realkey2", 1.0_8)]
    s = transfer("scalar..", 1_8)

    call find4(a, 2, 2, "mnop", found)
    if (found /= 3) error stop 1
    call find4(b, 2, 3, "efgh", found)
    if (found /= 4) error stop 2
    call find4(b, 2, 3, "none", found)
    if (found /= 0) error stop 3
    call find4(r, 2, 2, "key2", found)
    if (found /= 4) error stop 4
    call store8(b, 3, 2)
    if (b(1) /= transfer("12345678", 1_8)) error stop 5
    if (b(2) /= transfer("replaced", 1_8)) error stop 6
    if (b(3) /= transfer("ijklmnop", 1_8)) error stop 7
    call store8(s, 1, 1)
    if (s /= transfer("replaced", 1_8)) error stop 8

    b = [5_8, -6_8, 7_8 * 2_8**33 + 1]
    half = transfer(b, half)
    call sum4(b, 6, total)
    if (total /= sum(half)) error stop 9
    call sum4(b(2), 3, total)
    if (total /= sum(half(3:5))) error stop 10

    ! Writing through the other kind changes the actual argument
    call scale4(b, 6, 4, -3)
    half(4) = -3 * half(4)
    if (any(b /= transfer(half, b))) error stop 11
    call scale4(b(2), 2, 1, 2)
    half(3) = 2 * half(3)
    if (any(b /= transfer(half, b))) error stop 12
    call fill8(half, 3, b(1))
    if (any(half(1:2) /= transfer(b(1), half))) error stop 13
    if (any(half(5:6) /= half(1:2))) error stop 14
end program

subroutine find4(keys, m, n, key, found)
    implicit none
    integer :: m, n, found, i, j
    character(4) :: keys(m, n), key
    found = 0
    do j = 1, n
        do i = 1, m
            if (keys(i, j) == key) found = i + (j - 1) * m
        end do
    end do
end subroutine

subroutine store8(keys, n, i)
    implicit none
    integer :: n, i
    character(8) :: keys(n)
    keys(i) = "replaced"
end subroutine

subroutine sum4(values, n, total)
    implicit none
    integer :: n, total
    integer(4) :: values(n)
    total = sum(values)
end subroutine

subroutine scale4(values, n, i, factor)
    implicit none
    integer :: n, i, factor
    integer(4) :: values(*)
    if (i > n) error stop 15
    values(i) = factor * values(i)
end subroutine

subroutine fill8(values, n, v)
    implicit none
    integer :: n
    integer(8) :: values(n), v
    values(:) = v
end subroutine
