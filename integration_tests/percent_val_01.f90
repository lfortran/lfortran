! %VAL(arg) passes an actual argument by value to a procedure with an implicit
! interface. Old codes keep the address of a buffer in an integer and pass it
! this way to a procedure that declares an array.
program percent_val_01
    use iso_c_binding, only: c_intptr_t, c_loc
    implicit none
    integer, target :: buffer(3, 2)
    integer, allocatable :: k
    integer, pointer :: p
    integer(c_intptr_t) :: address, addresses(2)
    integer :: n, total
    integer, external :: by_value_sum, sum_buffer
    external :: by_value_types, fill, add_one, mixed, alternate

    n = 7
    call by_value_types(%val(n), %val(8_8), %VAL(1.5), % val (2.5d0), %val(n > 3))
    if (n /= 7) error stop

    ! The same procedure, by value and by reference
    allocate(k)
    k = 3
    allocate(p)
    p = 4
    if (by_value_sum(%val(k), %val(p), n) /= 14) error stop
    if (by_value_sum(%val(k + 1), %val(2*p), 5) /= 17) error stop
    if (k /= 3 .or. p /= 4 .or. n /= 7) error stop

    ! An address, to procedures in this file and in another one
    address = transfer(c_loc(buffer), address)
    addresses = address
    call fill(%val(address), 3, 2, 10)
    if (any(buffer /= reshape([11, 21, 31, 12, 22, 32], [3, 2]))) error stop
    call fill_external(%val(addresses(2)), 3, 2, 100)
    if (any(buffer /= reshape([101, 201, 301, 102, 202, 302], [3, 2]))) error stop
    if (sum_buffer(%val(addresses(1)), 6) /= 1209) error stop

    call add_one(%val(address + 4), 5)
    if (any(buffer /= reshape([101, 202, 302, 103, 203, 303], [3, 2]))) error stop

    ! By reference again after a call by value, and character arguments
    call fill(buffer, 3, 2, 1)
    if (any(buffer /= reshape([2, 3, 4, 3, 4, 5], [3, 2]))) error stop
    total = 0
    call mixed('ab', %val(address), 6, 'cde', total)
    if (total /= 21 + 5) error stop

    ! With an alternate return
    call alternate(*10, %val(address), 6)
    error stop
10  if (sum(buffer) /= 0) error stop

    deallocate(k, p)
    print *, "ok"
end program

subroutine fill(a, m, n, scale)
    implicit none
    integer :: m, n, scale, a(m, n), i, j
    do j = 1, n
        do i = 1, m
            a(i, j) = i*scale + j
        end do
    end do
end subroutine

subroutine add_one(a, n)
    implicit none
    integer, intent(in) :: n
    integer, intent(inout) :: a(n)
    a = a + 1
end subroutine

integer function sum_buffer(a, n)
    implicit none
    integer :: n, a(n)
    sum_buffer = sum(a)
end function

subroutine mixed(s, a, n, t, total)
    implicit none
    character(*) :: s, t
    integer :: n, a(*), total, i
    do i = 1, n
        total = total + a(i)
    end do
    if (s /= 'ab' .or. t /= 'cde') error stop
    total = total + len(s) + len(t)
end subroutine

subroutine alternate(*, a, n)
    implicit none
    integer :: n, a(n)
    a = 0
    return 1
end subroutine
