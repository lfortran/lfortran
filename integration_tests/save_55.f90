! A SAVE statement without a list does not save a function result or a dummy
! argument (F2023 8.6.14): every active call has its own.
module save_55_mod
    implicit none
contains
    recursive function digits(n) result(r)
        integer, intent(in) :: n
        save
        integer :: r, t
        r = n
        if (n > 1) then
            t = digits(n - 1)
            r = r + 10*t
        end if
    end function

    recursive function table(n) result(r)
        integer, intent(in) :: n
        save
        integer :: r(3)
        r = n
        if (n > 0) r(2:) = r(2:) + sum(table(n - 1))
    end function

    recursive function letters(n) result(r)
        integer, intent(in) :: n
        save
        character(3) :: r
        r = repeat(achar(iachar("a") + n), 3)
        if (n > 0) r(1:n) = letters(n - 1)
    end function

    recursive function values(n) result(r)
        integer, intent(in) :: n
        save
        integer, allocatable :: r(:)
        integer, allocatable :: work(:)
        integer :: calls = 0
        calls = calls + 1
        if (.not. allocated(work)) allocate(work(calls))
        allocate(r(n))
        r = n
        if (n > 1) r = r + sum(values(n - 1))
        r = r + size(work) - 1
    end function
end module

program save_55
    use save_55_mod
    implicit none
    if (digits(3) /= 123) error stop
    if (digits(4) /= 1234) error stop
    if (any(table(2) /= [2, 5, 5])) error stop
    if (letters(2) /= "abc") error stop
    if (any(values(1) /= [1])) error stop
    if (any(values(3) /= [9, 9, 9])) error stop
end program
