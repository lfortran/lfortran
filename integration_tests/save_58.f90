! A SAVE statement without a list in a `module procedure` body and in a BLOCK
module save_58_mod
    implicit none
    interface
        module subroutine count1(start, n)
            logical, intent(in) :: start
            integer, intent(out) :: n
        end subroutine
        recursive module function digits(n) result(r)
            integer, intent(in) :: n
            integer :: r
        end function
        recursive module subroutine unsaved(k)
            integer, intent(in) :: k
        end subroutine
        module subroutine automatic(n, s, calls)
            integer, intent(in) :: n
            character(8), intent(out) :: s
            integer, intent(out) :: calls
        end subroutine
    end interface
end module

submodule (save_58_mod) save_58_sub
    implicit none
contains
    module procedure count1
        save
        integer :: c
        real :: w(3)
        if (start) then
            c = 0
            w = 0
        end if
        c = c + 1
        w = w + 1
        n = c + nint(sum(w))
    contains
        recursive subroutine inner(k)
            integer, intent(in) :: k
            integer :: l
            l = k
            if (k > 0) call inner(k - 1)
            if (l /= k) error stop
        end subroutine
    end procedure

    module procedure digits
        save
        integer :: t
        r = n
        if (n > 1) then
            t = digits(n - 1)
            r = r + 10*t
        end if
    end procedure

    module procedure unsaved
        integer :: l
        l = k
        if (k > 0) call unsaved(k - 1)
        if (l /= k) error stop
    end procedure

    module procedure automatic
        save
        character(n) :: c
        integer :: k
        if (n == 3) k = 0
        k = k + 1
        c = "abcdefgh"
        s = c
        calls = k
    end procedure
end submodule

recursive subroutine count2(k, n)
    implicit none
    integer, intent(in) :: k
    integer, intent(out) :: n
    integer :: l
    l = k
    block
        save
        integer :: c
        real :: w(3), a(k)
        character(4) :: s
        integer, parameter :: one = 1
        a = 1
        if (k == 1) then
            c = 0
            w = 0
            s = ""
        end if
        c = c + one
        w = w + 1
        s = trim(s) // "x"
        n = c + nint(sum(w)) + len_trim(s)
        if (size(a) /= k .or. nint(sum(a)) /= k) error stop
        block
            integer :: inner
            inner = k
            if (k > 1) call check(k - 1)
            if (inner /= k) error stop
        end block
    end block
    if (l /= k) error stop
contains
    recursive subroutine check(k)
        integer, intent(in) :: k
        block
            integer :: b
            b = k
            if (k > 0) call check(k - 1)
            if (b /= k) error stop
        end block
    end subroutine
end subroutine

! The SAVE statement of the host does not apply to the variables of its BLOCK
recursive subroutine host(k)
    implicit none
    integer, intent(in) :: k
    save
    integer :: h
    block
        integer :: b
        b = k
        if (k > 0) call host(k - 1)
        if (b /= k) error stop
    end block
    h = 0
end subroutine

! The SAVE statement of a BLOCK does not apply to its host or to a later BLOCK
recursive subroutine later(k)
    implicit none
    integer, intent(in) :: k
    integer :: l
    l = k
    block
        save
        integer :: s
        s = k
    end block
    block
        integer :: b
        b = k
        if (k > 0) call later(k - 1)
        if (b /= k) error stop
    end block
    if (l /= k) error stop
end subroutine

subroutine clobber()
    implicit none
    integer :: a(400)
    a = -7
    if (sum(a) /= -2800) error stop
end subroutine

program save_58
    use save_58_mod
    implicit none
    character(8) :: s
    integer :: i, n
    do i = 1, 3
        call count1(i == 1, n)
        if (n /= 4*i) error stop
        call clobber()
        call count2(i, n)
        if (n /= 5*i) error stop
        call clobber()
    end do
    if (digits(3) /= 123) error stop
    call unsaved(3)
    call automatic(3, s, n)
    if (s /= "abc" .or. n /= 1) error stop
    call clobber()
    call automatic(5, s, n)
    if (s /= "abcde" .or. n /= 2) error stop
    call host(3)
    call later(3)
end program
