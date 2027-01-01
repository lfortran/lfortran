module string_negative_result_len_01_mod
    ! A character function whose result length expression is negative returns
    ! a string of zero length (F2018 7.4.4.2), also in an expression.
    implicit none
    type :: t
        integer :: n = -2
    contains
        procedure :: name => t_name
    end type
    interface operator(.cut.)
        module procedure cut
    end interface
contains

    pure integer function shorter(s)
        character(len=*), intent(in) :: s
        shorter = len(s) - 2
    end function

    pure function chop(s) result(r)
        character(len=*), intent(in) :: s
        character(len=shorter(s)) :: r
        r = s
    end function

    pure function cut(s, n) result(r)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        character(len=n) :: r
        r = s
    end function

    pure function cut_array(s, n) result(r)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        character(len=n) :: r(2)
        r = s
    end function

    elemental function chop3(s) result(r)
        character(len=*), intent(in) :: s
        character(len=len(s)-3) :: r
        r = s
    end function

    function t_name(self) result(r)
        class(t), intent(in) :: self
        character(len=self%n) :: r
        r = "name"
    end function

    subroutine check(s, expected)
        character(len=*), intent(in) :: s, expected
        if (len(s) /= len(expected)) error stop 1
        if (s /= expected) error stop 2
    end subroutine

end module

program string_negative_result_len_01
    use string_negative_result_len_01_mod
    implicit none
    character(len=:), allocatable :: a
    type(t) :: x
    integer :: k
    k = -3

    call check(cut("ab", k) // "x", "x")
    call check("y" // cut("ab", k) // "x", "yx")
    call check(chop("") // "x", "x")
    call check(chop("abcd") // "x", "abx")
    call check(cut("ab", k), "")
    call check(chop3("ab") // "x", "x")
    call check(("ab" .cut. k) // "x", "x")
    call check(x%name() // "x", "x")
    call check(trim(cut("ab", k)) // "x", "x")

    if (chop("") // "x" /= "x") error stop 3
    if (cut("ab", k) /= "") error stop 4
    if (len(cut("ab", k)) /= 0) error stop 5
    if (len(cut("ab", k) // "x") /= 1) error stop 6
    if (len(cut_array("ab", k)) /= 0) error stop 7
    if (size(cut_array("ab", k)) /= 2) error stop 8
    if (any(chop3(["ab", "cd"]) // "x" /= "x")) error stop 14

    a = cut("ab", k) // "x"
    if (len(a) /= 1) error stop 9
    if (a /= "x") error stop 10
    a = cut("ab", k)
    if (len(a) /= 0) error stop 11
    k = 3
    a = cut("ab", k) // "x"
    if (len(a) /= 4) error stop 12
    if (a /= "ab x") error stop 13
    print *, a
end program
