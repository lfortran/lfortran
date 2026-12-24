! Generic interfaces, operators and assignment that a procedure with ENTRY
! statements gets by its own USE statement.
module entry_generic_01_vec
    implicit none
    private
    type, public :: vec
        integer :: x = 0
    end type
    public :: operator(+), assignment(=), operator(.twice.), code
    interface operator(+)
        module procedure add_vec
    end interface
    interface assignment(=)
        module procedure set_vec
    end interface
    interface operator(.twice.)
        module procedure twice_vec
    end interface
    interface code
        module procedure code_int, code_real
    end interface
contains
    pure function add_vec(a, b) result(c)
        type(vec), intent(in) :: a, b
        type(vec) :: c
        c%x = a%x + b%x + 100
    end function
    pure subroutine set_vec(a, i)
        type(vec), intent(out) :: a
        integer, intent(in) :: i
        a%x = -i
    end subroutine
    pure integer function twice_vec(a)
        type(vec), intent(in) :: a
        twice_vec = 2*a%x
    end function
    pure integer function code_int(i)
        integer, intent(in) :: i
        code_int = i + 1
    end function
    pure integer function code_real(r)
        real, intent(in) :: r
        code_real = int(r) + 2
    end function
end module

module entry_generic_01_work
    implicit none
contains
    subroutine first(n, k)
        use entry_generic_01_vec
        integer, intent(in) :: n
        integer, intent(in) :: m
        integer, intent(out) :: k
        type(vec) :: a, b
        k = code(n)
        goto 10
        entry second(m, k)
        k = code(real(m))
10      a = 3
        b = a + a
        k = 1000*k + .twice. b
    end subroutine

    integer function int_code(n)
        use entry_generic_01_vec, only: code
        integer, intent(in) :: n
        integer :: real_code
        int_code = code(n)
        return
        entry real_code(n)
        real_code = code(real(n))
    end function
end module

program entry_generic_01
    use entry_generic_01_work
    implicit none
    integer :: k
    call first(1, k)
    if (k /= 2188) error stop 1
    call second(1, k)
    if (k /= 3188) error stop 2
    if (int_code(3) /= 4) error stop 3
    if (real_code(3) /= 5) error stop 4
    print *, "ok"
end program
