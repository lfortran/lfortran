! Automatic len PDT objects whose len is only known at run time, declared in
! BLOCK constructs of the main program and in a subroutine (8.3): a scalar
! and an array type(t(n)) :: x(3). A component of a whole array section is
! assigned in DO CONCURRENT (x(1:3)%a(i) = i is valid because a(:) is not
! allocatable, 9.4.2), and the whole array is written with an explicit format
! to an internal unit: only components are output, not the len (12.6.3).
module pdt_len_32_m
    implicit none

    type :: pdt_t(n)
        integer, len :: n
        integer :: a(n)
    end type

contains

    pure integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    subroutine fill_and_print(n, str)
        integer, intent(in) :: n
        character(len=*), intent(out) :: str
        type(pdt_t(n)) :: x(3)
        integer :: i
        do concurrent (i = 1:n)
            x(1:3)%a(i) = i
        end do
        x(2)%a = 10 * x(2)%a
        write(str, "(*(i0,:,1x))") x
    end subroutine

end module

program pdt_len_32
    use pdt_len_32_m
    implicit none
    integer :: n, i, k
    character(len=100) :: str

    n = rt(3)
    block
        type(pdt_t(n)) :: x(3)
        type(pdt_t(n + 1)) :: s
        if (size(x) /= 3) error stop "size(x)"
        if (x(1)%n /= 3 .or. s%n /= 4) error stop "block lens"
        if (size(x(3)%a) /= 3 .or. size(s%a) /= 4) error stop "block sizes"
        do concurrent (i = 1:n)
            x(1:3)%a(i) = i
        end do
        x(3:1:-2)%a(1) = -1
        s%a = [(i * i, i = 1, n + 1)]
        write(str, "(*(i0,:,1x))") x
        if (str /= "-1 2 3 1 2 3 -1 2 3") error stop "write(x)"
        write(str, "(*(i0,:,1x))") s
        if (str /= "1 4 9 16") error stop "write(s)"
        write(str, "(*(i0,:,1x))") x(2:3)%a(2), s%n, x%n
        if (str /= "2 2 4 3") error stop "write(sections and inquiries)"
    end block

    call fill_and_print(rt(2), str)
    if (str /= "1 2 10 20 1 2") error stop "fill_and_print(2)"
    call fill_and_print(rt(4), str)
    if (str /= "1 2 3 4 10 20 30 40 1 2 3 4") error stop "fill_and_print(4)"

    ! A new automatic object is created on each execution of the BLOCK.
    do k = 1, 3
        block
            type(pdt_t(rt(k))) :: y
            if (y%n /= k .or. size(y%a) /= k) error stop "block in loop"
            y%a = k
            if (sum(y%a) /= k * k) error stop "block in loop sum"
        end block
    end do
    print *, "ok"
end program
