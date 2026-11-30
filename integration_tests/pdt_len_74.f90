! NAMELIST I/O of len-parameterized objects: a namelist group containing a
! whole object, a component-qualified input designator, and a round trip
! through a scratch file; type parameters are not components and are not
! transferred (13.11, 12.6.3).
module pdt_len_74_m
    implicit none
    type :: rec(n)
        integer, len :: n
        integer :: a(n)
        character(len=n) :: s
        real :: r
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    subroutine run(n)
        integer, intent(in) :: n
        type(rec(n)) :: x, y
        integer :: u, i
        namelist /grp/ x
        do i = 1, n
            x%a(i) = i*i
        end do
        x%s = repeat("m", n)
        x%r = 0.5
        open(newunit=u, status="scratch", delim="apostrophe")
        write(u, nml=grp)
        rewind(u)
        y = x
        x%a = 0
        x%s = ""
        x%r = 0
        read(u, nml=grp)
        close(u)
        if (any(x%a /= y%a) .or. x%s /= y%s .or. x%r /= 0.5) error stop "namelist roundtrip runtime"
    end subroutine
end module

program pdt_len_74
    use pdt_len_74_m
    implicit none
    type(rec(3)) :: x
    integer :: u
    namelist /grp/ x

    x%a = [1, 2, 3]
    x%s = "abc"
    x%r = 1.25
    open(newunit=u, status="scratch", delim="quote")
    write(u, '(a)') "&grp x%a(2)=20, x%s='xyz' /"
    rewind(u)
    read(u, nml=grp)
    close(u)
    if (any(x%a /= [1, 20, 3]) .or. x%s /= "xyz" .or. x%r /= 1.25) error stop "component designators"
    call run(rt(2))
    call run(rt(5))
    print *, "ok"
end program
