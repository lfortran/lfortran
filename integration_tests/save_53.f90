module save_53_mod
    implicit none
    integer :: n = 3
end module save_53_mod

program save_53
    ! A SAVE statement without a list saves the allowed objects only: automatic
    ! objects, whose size depends on a run-time value, are not saved.
    use save_53_mod
    implicit none
    call check(2, 6.0, 1)
    n = 4
    call check(5, 10.0, 2)
contains
    subroutine check(l, total, calls)
        integer, intent(in) :: l, calls
        real, intent(in) :: total
        save
        integer :: i, count = 0
        real :: w(n)
        character(8) :: c(n)
        character(l) :: s
        character(l) :: t(n)
        character(8) :: last
        if (calls > 1) then
            if (last /= "abc") error stop 1
        end if
        do i = 1, n
            w(i) = i
            c(i) = "abc"
            t(i) = "xyzxyz"
        end do
        s = "12345678"
        last = c(n)
        count = count + 1
        if (count /= calls) error stop 2
        if (size(w) /= n .or. size(c) /= n .or. size(t) /= n) error stop 3
        if (abs(sum(w) - total) > 1e-6) error stop 4
        if (any(c /= "abc")) error stop 5
        if (len(s) /= l .or. s(l:l) /= char(48 + l)) error stop 6
        if (len(t) /= l .or. t(n) /= t(1)) error stop 7
    end subroutine check
end program save_53
