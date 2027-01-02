! An INTRINSIC statement does not apply in an inner scope that declares the
! name itself (F2018 19.5.1.4), see #15648 and #20330.

integer function sign(i)
    implicit none
    integer, intent(in) :: i
    sign = i + 41
end function

function twice(a) result(r)
    implicit none
    integer, intent(in) :: a(:)
    integer :: r(size(a))
    r = 2 * a
end function

module explicit_intrinsic_02_mod
    implicit none
    type :: t
        integer :: size(3) = [1, 2, 3]
    end type
contains
    integer function largest(a)
        type(t), intent(in) :: a
        largest = maxval(a%size)
    end function

    pure integer function max(i, j)
        integer, intent(in) :: i, j
        max = i + j
    end function

    pure function pad(s, n) result(r)
        character(*), intent(in) :: s
        integer, intent(in) :: n
        character(max(len(s), n)) :: r
        r = s
    end function
end module

program explicit_intrinsic_02
    implicit none
    intrinsic :: sin, sign, size, max, char, acosh
    integer :: iachar(2) = [7, 8]

    call local_array()
    call character_variable()
    call procedure_pointer()
    call interface_body()
    call statement_function()
    call constructs()
    call component()
    call type_declaration()
    call closer_intrinsic_statement()
    call function_result_length()
    call intrinsic_argument()
    call interface_body_in_block()
    if (iachar(2) /= 8) error stop 1

    ! Here the statement applies.
    if (abs(sin(0.0)) > 1e-6) error stop 2
    if (sign(3, -1) /= -3) error stop 3
    if (size([1, 2]) /= 2) error stop 4
    if (max(3, 4) /= 4) error stop 5
    if (char(65) /= "A") error stop 6
    print *, "ok"

contains

    subroutine local_array()
        real :: sin(3)
        sin = [1.0, 2.0, 3.0]
        sin(1) = 5.0
        if (abs(sin(1) - 5.0) > 1e-6) error stop 10
        if (abs(sin(2) - 2.0) > 1e-6) error stop 11
    end subroutine

    subroutine character_variable()
        character(5) :: char
        char = "hello"
        if (char(2:3) /= "el") error stop 12
    end subroutine

    subroutine procedure_pointer()
        use explicit_intrinsic_02_mod, only: t, largest
        procedure(largest), pointer :: size
        size => largest
        if (size(t()) /= 3) error stop 13
    end subroutine

    subroutine interface_body()
        interface
            integer function sign(i)
                integer, intent(in) :: i
            end function
        end interface
        block
            if (sign(1) /= 42) error stop 14
        end block
    end subroutine

    subroutine statement_function()
        real :: sin, x
        sin(x) = x + 1
        if (abs(sin(3.0) - 4.0) > 1e-6) error stop 15
    end subroutine

    subroutine constructs()
        integer :: a(3)
        a = [10, 20, 30]
        associate (sin => a)
            if (sin(2) /= 20) error stop 16
        end associate
        block
            integer :: size(3)
            size = a + 1
            if (size(2) /= 21) error stop 17
        end block
    end subroutine

    subroutine component()
        use explicit_intrinsic_02_mod, only: t
        type(t) :: x
        if (x%size(2) /= 2) error stop 18
    end subroutine

    ! This only declares the type of the intrinsic function.
    subroutine type_declaration()
        real :: sin
        if (abs(sin(0.0)) > 1e-6) error stop 19
    end subroutine

    ! The host declares an array with this name.
    subroutine closer_intrinsic_statement()
        intrinsic :: iachar
        integer :: a(iachar("A"))
        a = iachar("B")
        if (sum(a) /= 65 * 66) error stop 20
    end subroutine

    ! The length of `pad` needs the function `max` of the module, but the name
    ! `max` is not declared here.
    subroutine function_result_length()
        use explicit_intrinsic_02_mod, only: pad
        if (len(pad("ab", 3)) /= 5) error stop 21
        if (max(2, 3) /= 3) error stop 22
    end subroutine

    ! LFortran adds a function `acosh` to this scope for the argument, but the
    ! program does not declare it here.
    subroutine intrinsic_argument()
        call check_argument(acosh)
        if (abs(acosh(2.0d0) - 1.3169578969248167d0) > 1e-12) error stop 23
    end subroutine

    ! The interface body does not access the array `size` of its host.
    subroutine interface_body_in_block()
        integer :: size(3)
        size = 5
        block
            interface
                function twice(a) result(r)
                    integer, intent(in) :: a(:)
                    integer :: r(size(a))
                end function
            end interface
            if (sum(twice(size)) /= 30) error stop 24
        end block
    end subroutine

    subroutine check_argument(f)
        interface
            real function f(x)
                real, intent(in) :: x
            end function
        end interface
        if (abs(f(2.0) - 1.3169579) > 1e-6) error stop 25
    end subroutine

end program
