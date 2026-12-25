! A program unit that does not reference an external procedure of the same file
! can use its name for a local entity: an ASSIGN variable, a statement function
! or a namelist group object. `later` is defined at the end of the file.
integer function func(k)
    integer :: k
    func = 100*k
end function

subroutine sub(k)
    integer :: k
    k = 77
end subroutine

subroutine assigned(k)
    implicit integer (f, l, s)
    integer :: k
    k = 0
    assign 10 to func
    go to func
    k = 100
10  k = k + 1
    assign 20 to sub
    go to sub
    k = 100
20  k = k + 1
    assign 30 to later
    go to later
    k = 100
30  k = k + 1
end subroutine

subroutine statement_function(x, k)
    implicit integer (l)
    real :: x
    integer :: k
    data n /3/
    func(j) = j + 0.5
    sub(j) = func(j)*2
    later(j) = j + n
    x = sub(4)
    k = later(5)
end subroutine

subroutine host(k)
    implicit integer (f)
    integer :: k
    func() = 6
    call internal()
contains
    subroutine internal()
        k = func()
    end subroutine
end subroutine

subroutine with_entry(k)
    implicit integer (f)
    integer :: k
    func(j) = j + 1
    k = func(1)
    return
    entry with_entry2(k)
    k = func(2)
end subroutine

subroutine group(k)
    implicit integer (f, l, s)
    integer :: k
    character(len=40) :: line
    namelist /g/ func, sub, later
    line = "&g func=5, sub=20, later=300 /"
    read(line, nml=g)
    k = func + sub + later
end subroutine

subroutine procedures(k)
    ! The names still refer to the external procedures here
    implicit integer (f)
    integer :: k
    call sub(k)
    k = k + func(2)
    call later(k)
end subroutine

program implicit_typing_34
    real :: x
    integer :: k
    call assigned(k)
    if (k /= 3) error stop 1
    call statement_function(x, k)
    if (x /= 9.0 .or. k /= 8) error stop 2
    call host(k)
    if (k /= 6) error stop 3
    call with_entry(k)
    if (k /= 2) error stop 4
    call with_entry2(k)
    if (k /= 3) error stop 5
    call group(k)
    if (k /= 325) error stop 6
    call procedures(k)
    if (k /= 278) error stop 7
end program

subroutine later(k)
    integer :: k
    k = k + 1
end subroutine
