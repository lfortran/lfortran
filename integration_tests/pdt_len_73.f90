! Intrinsic I/O of len-parameterized objects: an explicit-format write of a
! whole object transfers only its components (never the type parameters),
! a whole array of objects is written in element then component order,
! list-directed and unformatted round trips through internal and scratch
! files, internal READ into a len-sized component, and IOLENGTH (12.6.3).
module pdt_len_73_m
    implicit none
    type :: rec(n)
        integer, len :: n
        integer :: a(n)
        character(len=n) :: s
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    subroutine run(n)
        integer, intent(in) :: n
        type(rec(n)) :: x, y, arr(2)
        character(len=200) :: buf
        character(len=20) :: fmt
        integer :: i, u, il
        do i = 1, n
            x%a(i) = 10*i
        end do
        x%s = repeat("q", n)
        write(fmt, '(a,i0,a)') "(", n, "i4,a)"
        write(buf, fmt) x
        if (len_trim(buf) /= 5*n) error stop "formatted width runtime"
        if (buf(4*n+1:5*n) /= repeat("q", n)) error stop "formatted char runtime"
        write(buf, *) x
        read(buf, *) y
        if (any(y%a /= x%a) .or. y%s /= x%s) error stop "list-directed roundtrip runtime"
        arr(1) = x
        arr(2) = y
        arr(2)%a = -arr(2)%a
        open(newunit=u, status="scratch", form="unformatted")
        write(u) arr
        rewind(u)
        arr(1)%a = 0
        arr(2)%s = repeat("z", n)
        read(u) arr
        close(u)
        if (any(arr(1)%a /= x%a) .or. any(arr(2)%a /= -x%a)) error stop "unformatted roundtrip"
        if (arr(2)%s /= x%s) error stop "unformatted char roundtrip"
        inquire(iolength=il) x
        if (il <= 0) error stop "iolength"
    end subroutine
end module

program pdt_len_73
    use pdt_len_73_m
    implicit none
    type(rec(3)) :: x, y, arr(2)
    character(len=80) :: buf

    x%a = [1, 2, 3]
    x%s = "abc"
    write(buf, '(3i3,a)') x
    if (buf /= "  1  2  3abc") error stop "formatted whole object"
    arr(1) = x
    arr(2)%a = [4, 5, 6]
    arr(2)%s = "def"
    write(buf, '(2(3i2,a3))') arr
    if (buf /= " 1 2 3abc 4 5 6def") error stop "formatted array of objects"
    write(buf, '(*(g0,:,","))') arr%a(2), x%n
    if (buf /= "2,5,3") error stop "component across array and inquiry"
    buf = "7 8 9"
    read(buf, *) y%a
    if (any(y%a /= [7, 8, 9])) error stop "internal read into component"
    buf = "xyz"
    read(buf, '(a)') y%s
    if (y%s /= "xyz") error stop "internal read into char component"
    write(buf, *) x
    read(buf, *) y
    if (any(y%a /= x%a) .or. y%s /= x%s) error stop "list-directed roundtrip"
    call run(rt(4))
    call run(rt(1))
    print *, "ok"
end program
