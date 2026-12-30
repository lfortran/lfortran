module equivalence_module_01_m
    ! Module variables of an EQUIVALENCE set share storage: an assignment of
    ! one is not dead if another one is read, or if only another one is
    ! assigned again. The sets have shifted, smaller and other types' objects.
    implicit none
    integer :: whole(4), same(4), short(2), shifted(2)
    equivalence (whole, same), (short(1), whole(1)), (shifted(1), whole(3))
    integer :: large(5), tail(4)
    equivalence (large(2), tail(1))
    real(4) :: r4(4)
    integer(4) :: i4(4)
    equivalence (r4, i4)
contains
    subroutine in_module(n)
        integer, intent(in) :: n
        whole = 7
        whole = same + n
        if (any(whole /= 7 + n)) error stop 1
        same = 5
        same = whole*n
        if (any(whole /= 5*n)) error stop 2
    end subroutine
end module

program equivalence_module_01
    use equivalence_module_01_m
    implicit none
    integer :: n, values(4)
    values = [4, -7, 9, 2]
    n = 3
    ! With --fast, LLVM turns this into one store, one load and one store.
    tail = values
    large(2:5) = 1 + n*(tail + 1)
    if (any(tail /= [16, -17, 31, 10])) error stop 3
    call in_module(n)
    call same_size(values, n)
    call other_size(values, n)
    call offsets(values, n)
    call types()
    print *, "ok"
contains
    subroutine same_size(v, n)
        integer, intent(in) :: v(4), n
        whole = v
        whole = 1 + n*(same + 1)
        if (any(whole /= 1 + n*(v + 1))) error stop 11
        same = v
        whole = 0
        same = whole + 1
        if (any(same /= 1)) error stop 12
    end subroutine

    subroutine other_size(v, n)
        integer, intent(in) :: v(4), n
        ! The second assignment covers a part of the first one only.
        whole = v
        short = n
        if (any(whole /= [n, n, v(3), v(4)])) error stop 21
        whole = v
        shifted = n
        if (any(same /= [v(1), v(2), n, n])) error stop 22
        ! Every element of the first one is assigned again.
        short = 8
        whole = v
        if (any(short /= v(1:2))) error stop 23
        short = n
        shifted = short
        short = 1
        if (any(whole /= [1, 1, n, n])) error stop 24
        short = n
        whole(2:3) = shifted
        short = whole(3:4)
        if (any(whole(1:2) /= [n, n])) error stop 25
    end subroutine

    subroutine offsets(v, n)
        integer, intent(in) :: v(4), n
        large = -1
        tail = v
        if (any(large /= [-1, v])) error stop 31
        large(2:5) = 1 + n*(tail + 1)
        if (any(tail /= 1 + n*(v + 1))) error stop 32
        tail = v
        large = 6
        tail = large(2:5) + 1
        if (any(large /= [6, 7, 7, 7, 7])) error stop 33
    end subroutine

    subroutine types()
        integer :: i
        r4 = 1.0
        r4 = transfer(i4, r4) + 1.0
        if (any(r4 /= 2.0)) error stop 41
        i4 = 0
        do i = 1, 4
            r4(i) = i
        end do
        i4 = i4 + 1
        if (any(r4 <= [1.0, 2.0, 3.0, 4.0])) error stop 42
    end subroutine
end program
