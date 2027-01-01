! An ENTRY result is not saved by a SAVE statement without a list
module save_56_mod
    implicit none
contains
    recursive function first(n) result(r)
        integer, intent(in) :: n
        integer :: r, r2
        save
        r = n
        if (n > 0) r = second(n - 1) + 10*r
        return
        entry second(n) result(r2)
        r2 = n
        if (n > 0) call append(r2, n)
    end function

    recursive subroutine append(k, n)
        integer, intent(inout) :: k
        integer, intent(in) :: n
        integer :: q
        q = second(n - 1)
        k = k*10 + q
    end subroutine

    recursive function table(n) result(r)
        integer, intent(in) :: n
        integer :: r(2), r2(2)
        save
        r = n
        return
        entry table2(n) result(r2)
        r2 = n
        if (n > 0) call append2(r2, n)
    end function

    recursive subroutine append2(k, n)
        integer, intent(inout) :: k(2)
        integer, intent(in) :: n
        integer :: q(2)
        q = table2(n - 1)
        k(2) = k(1)*10 + q(2)
    end subroutine
end module

program save_56
    use save_56_mod
    implicit none
    if (second(3) /= 60) error stop
    if (first(3) /= 60) error stop
    if (any(table(2) /= [2, 2])) error stop
    if (any(table2(3) /= [3, 60])) error stop
end program
