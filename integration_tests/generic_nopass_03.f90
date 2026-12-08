module generic_nopass_03_m
    implicit none
    type :: t
    contains
        procedure, nopass :: mk
        procedure, nopass :: mkr
        generic :: make => mk
        generic :: make2 => mk, mkr
    end type
contains
    integer function mk(n, add)
        integer, intent(in) :: n
        integer, intent(in), optional :: add
        mk = 100*n
        if (present(add)) mk = mk + add
    end function

    integer function mkr(x, add)
        real, intent(in) :: x
        integer, intent(in), optional :: add
        mkr = int(1000*x)
        if (present(add)) mkr = mkr + add
    end function
end module

program generic_nopass_03
    use generic_nopass_03_m
    implicit none
    type(t) :: a
    class(t), allocatable :: c
    integer :: r

    r = a%make(2, add=10)
    if (r /= 210) error stop 1
    r = a%make(n=2)
    if (r /= 200) error stop 2
    r = a%make(add=1, n=3)
    if (r /= 301) error stop 3
    r = 1 + a%make2(2, add=10)
    if (r /= 211) error stop 4
    r = a%make2(2.0, add=5)
    if (r /= 2005) error stop 5
    r = a%make(2, 10)
    if (r /= 210) error stop 6

    allocate(c)
    r = c%make(4, add=2)
    if (r /= 402) error stop 7
    r = c%make2(x=3.0)
    if (r /= 3000) error stop 8
    print *, "ok"
end program
