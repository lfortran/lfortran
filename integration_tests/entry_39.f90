! DATA and connected EQUIVALENCE sets in procedures with ENTRY points: the
! initial value belongs to the shared storage, which is saved between calls.
module entry_39_m
    implicit none
contains
    subroutine mixed(n, calls)
        integer, intent(in) :: n, calls
        integer :: a(6), b(2), k, di(2)
        integer(2) :: half(2)
        integer(8) :: big
        real :: r(2)
        real(8) :: d
        equivalence (a(2), b(1)), (a(5), k), (a(1), half(1))
        equivalence (d, di(1))
        equivalence (big, r(1))
        data b /2, 3/, k /50/
        data half /7, 0/
        data d /1.0d0/
        data r /1.0, 2.0/
        if (any(a(1:3) /= [7, 2, 4]) .or. a(5) /= 51) error stop
        if (d /= 2) error stop
        a(2) = a(2) + n
        return
        entry mixed_a(n, calls)
        if (calls == 1) then
            if (any(a(1:3) /= [7, 2, 3]) .or. a(5) /= 50) error stop
        else
            if (any(a(1:3) /= [8, 12, 4]) .or. a(5) /= 51) error stop
        end if
        b(2) = b(2) + n
        k = k + 1
        d = d + 1
        r(2) = r(2) + n
        return
        entry mixed_b()
        if (any(b /= [12, 4]) .or. k /= 51) error stop
        if (any(r /= [1.0, 3.0])) error stop
        if (big /= transfer(r, big)) error stop
        half(1) = half(1) + 1_2
    end subroutine

    ! b is saved, x and y belong to each instance
    recursive subroutine rec(n)
        integer, intent(in) :: n
        integer :: a(3), b(2), x(3), y
        equivalence (a(2), b(1)), (x(3), y)
        data b /10, 20/
        y = n
        b(1) = b(1) + 1
        if (n > 0) call rec_a(n - 1)
        if (x(3) /= n) error stop
        return
        entry rec_a(n)
        x(3) = 100 + n
        b(2) = b(2) + 1
        if (n > 0) call rec(n - 1)
        if (y /= 100 + n) error stop
        return
        entry rec_check(n)
        if (any(a(2:3) /= [10, 20] + n)) error stop
    end subroutine

    ! Initial values from declarations and DATA in one group
    subroutine declared(n)
        integer, intent(in) :: n
        integer :: a(4), b(2) = [7, 8], z
        equivalence (a(3), b(1)), (a(1), z)
        data z /5/, a(2) /6/
        if (any(a /= [5, 6, 7, 8])) error stop
        a(3) = a(3) + n
        return
        entry declared_a(n)
        if (any(b /= [7 + n, 8]) .or. z /= 5) error stop
    end subroutine
end module

subroutine entry_39_characters(n)
    implicit none
    integer :: n
    character(8) :: c
    character(2) :: q(4), w
    character(1) :: ch(8)
    equivalence (c, q(1), ch(1)), (q(3), w)
    data q(2) /'xy'/, w /'pq'/
    data ch(1) /'a'/, ch(2) /'b'/, q(4) /'zz'/
    if (c /= 'abxypqzz') error stop
    q(2)(1:1) = char(ichar('0') + n)
    return
    entry entry_39_characters_a(n)
    if (c /= 'ab' // char(ichar('0') + n) // 'ypqzz' .or. w /= 'pq') error stop
end subroutine

! One DATA statement gives values to parts of two overlapping variables
subroutine entry_39_parts(n)
    implicit none
    integer :: n
    character(4) :: name(3)
    character(2) :: h(6)
    equivalence (name(1), h(1))
    data name(1) /'AbCd'/, h(3) /'Xy'/, h(4) /'Zw'/, name(3) /'last'/
    if (any(name /= ['AbCd', 'XyZw', 'last'])) error stop
    h(4) = 'ab'
    return
    entry entry_39_parts_a(n)
    if (any(h /= ['Ab', 'Cd', 'Xy', 'ab', 'la', 'st'])) error stop
end subroutine

! DATA after the ENTRY statement, and saved storage without an initial value
integer function entry_39_fun(n)
    implicit none
    integer :: n, entry_39_fun_a, i, a(5), b(5), c(3)
    save c
    equivalence (a(1), b(1)), (c(1), i)
    if (n == 1) c = 0
    i = i + n
    entry_39_fun = a(5) + b(1)
    return
    entry entry_39_fun_a(n)
    data (b(i), i = 1, 5) /1, 2, 3, 4, 5/
    b(5) = b(5) + n
    c(1) = c(1) + 1
    entry_39_fun_a = a(5)*1000 + i
end function

! The second set overlaps the first one, and the storage of whole arrays
subroutine entry_39_overlap(n)
    implicit none
    integer :: n, i, a(10), b(3), c(2)
    equivalence (a, b), (a(4), c)
    do i = 1, 10
        a(i) = i*n
    end do
    if (any(b /= [1, 2, 3]*n) .or. any(c /= [4, 5]*n)) error stop
    return
    entry entry_39_overlap_a(n)
    b = n
    c = n + 1
    a(6) = 0
    if (any(a(1:6) /= [n, n, n, n + 1, n + 1, 0])) error stop
end subroutine

program entry_39
    use entry_39_m
    implicit none
    integer, external :: entry_39_fun, entry_39_fun_a
    call mixed_a(1, 1)
    call mixed(10, 2)
    call mixed_b()
    call mixed_a(3, 4)
    call rec(3)
    call rec_check(2)
    call declared(2)
    call declared_a(2)
    call entry_39_characters(4)
    call entry_39_characters_a(4)
    call entry_39_parts(1)
    call entry_39_parts_a(1)
    if (entry_39_fun(1) /= 6) error stop
    if (entry_39_fun_a(2) /= 7002) error stop
    if (entry_39_fun(3) /= 8) error stop
    if (entry_39_fun_a(4) /= 11006) error stop
    call entry_39_overlap(2)
    call entry_39_overlap_a(3)
    print *, "ok"
end program
