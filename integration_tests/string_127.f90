program string_127
    implicit none
    integer :: k
    character(len=2) :: arr(2)

    ! Compile-time negative, zero, and positive character function result lengths
    print *, len(f(-2))
    if (len(f(-2)) /= 0) error stop 1
    if (f(-2) /= "") error stop 2
    if (len(f(0)) /= 0) error stop 3
    if (f(0) /= "") error stop 4
    if (len(f(2)) /= 2) error stop 5
    if (f(2) /= "ab") error stop 6

    ! Run-time negative and positive character function result lengths
    k = -2
    if (len(f(k)) /= 0) error stop 7
    if (f(k) /= "") error stop 8
    k = 3
    if (len(f(k)) /= 3) error stop 9
    if (f(k) /= "abc") error stop 10

    ! Specification expression evaluating to a negative length
    if (len(g(2)) /= 0) error stop 11
    if (g(2) /= "") error stop 12
    k = 2
    if (len(g(k)) /= 0) error stop 13
    if (g(k) /= "") error stop 14
    if (len(g(7)) /= 2) error stop 15
    if (g(7) /= "ab") error stop 16

    ! Character array function result with negative element length
    if (len(fa(-2)) /= 0) error stop 17
    k = -2
    if (len(fa(k)) /= 0) error stop 18
    arr = fa(2)
    if (arr(1) /= "ab" .or. arr(2) /= "ab") error stop 19

contains

    function f(n) result(r)
        integer, intent(in) :: n
        character(len=n) :: r
        r = "abc"
    end function f

    function g(n) result(r)
        integer, intent(in) :: n
        character(len=n-5) :: r
        r = "abc"
    end function g

    function fa(n) result(r)
        integer, intent(in) :: n
        character(len=n) :: r(2)
        r = "abc"
    end function fa

end program string_127
