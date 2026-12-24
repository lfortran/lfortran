! A SAVE statement without a list before an interface body does not save
! automatic objects, and saves the other local variables
subroutine letters(n, res, calls)
    implicit none
    integer, intent(in) :: n
    character(8), intent(out) :: res
    integer, intent(out) :: calls
    save
    interface
        subroutine unused(x)
            integer :: x
        end subroutine
    end interface
    character(len=n) :: c
    integer :: k = 0
    c = "abcdefgh"
    k = k + 1
    calls = k
    res = c
end subroutine

subroutine total(n, res)
    implicit none
    integer, intent(in) :: n
    integer, intent(out) :: res
    save
    interface
        subroutine unused(x)
            integer :: x
        end subroutine
    end interface
    integer :: w(n)
    w = n
    res = sum(w) + size(w)
end subroutine

program save_57
    implicit none
    character(8) :: res
    integer :: calls, t
    call letters(3, res, calls)
    if (res /= "abc" .or. calls /= 1) error stop
    call letters(5, res, calls)
    if (res /= "abcde" .or. calls /= 2) error stop
    call total(3, t)
    if (t /= 12) error stop
    call total(50, t)
    if (t /= 2550) error stop
    call total(4, t)
    if (t /= 20) error stop
end program
