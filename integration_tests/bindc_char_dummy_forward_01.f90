module bindc_char_dummy_forward_01_m
use iso_c_binding, only: c_char, c_int
implicit none
contains

    subroutine k(c) bind(c)
        character(kind=c_char) :: c(*)
        c(3) = 'k'
    end subroutine

    subroutine h(c) bind(c)
        character(kind=c_char) :: c(*)
        if (c(1) /= 'a') error stop
        c(2) = 'h'
    end subroutine

    subroutine h4(c) bind(c)
        character(kind=c_char) :: c(4)
        c(4) = 'z'
    end subroutine

    subroutine h_chain(c) bind(c)
        character(kind=c_char) :: c(*)
        c(2) = 'h'
        call k(c)
    end subroutine

    integer(c_int) function count_x(c, n) bind(c) result(r)
        character(kind=c_char) :: c(*)
        integer(c_int), value :: n
        integer :: i
        r = 0
        do i = 1, n
            if (c(i) == 'x') r = r + 1
        end do
    end function

    ! assumed-size dummy forwarded to a bind(c) assumed-size dummy
    subroutine g_star(c) bind(c)
        character(kind=c_char) :: c(*)
        call h(c)
    end subroutine

    ! explicit-shape dummy forwarded to a bind(c) assumed-size dummy
    subroutine g_four(c) bind(c)
        character(kind=c_char) :: c(4)
        call h(c)
    end subroutine

    ! assumed-size dummy forwarded to a bind(c) explicit-shape dummy
    subroutine g_to_four(c) bind(c)
        character(kind=c_char) :: c(*)
        call h4(c)
    end subroutine

    ! runtime-size dummy forwarded to a bind(c) assumed-size dummy
    subroutine g_n(c, n) bind(c)
        integer(c_int), value :: n
        character(kind=c_char) :: c(n)
        call h(c)
    end subroutine

    ! forwarded through three bind(c) levels
    subroutine g_chain(c) bind(c)
        character(kind=c_char) :: c(*)
        call h_chain(c)
    end subroutine

    ! forwarded to a bind(c) function
    integer(c_int) function g_count(c) bind(c) result(r)
        character(kind=c_char) :: c(4)
        r = count_x(c, 4_c_int)
    end function

end module

program bindc_char_dummy_forward_01
use iso_c_binding, only: c_char, c_int
use bindc_char_dummy_forward_01_m
implicit none
character(kind=c_char) :: b(4)

b = ['a', 'x', 'x', 'x']
call g_star(b)
if (any(b /= ['a', 'h', 'x', 'x'])) error stop

b = ['a', 'x', 'x', 'x']
call g_four(b)
if (any(b /= ['a', 'h', 'x', 'x'])) error stop

b = ['a', 'x', 'x', 'x']
call g_to_four(b)
if (any(b /= ['a', 'x', 'x', 'z'])) error stop

b = ['a', 'x', 'x', 'x']
call g_n(b, 4_c_int)
if (any(b /= ['a', 'h', 'x', 'x'])) error stop

b = ['a', 'x', 'x', 'x']
call g_chain(b)
if (any(b /= ['a', 'h', 'k', 'x'])) error stop

b = ['a', 'x', 'y', 'x']
if (g_count(b) /= 2) error stop

print *, b
end program
