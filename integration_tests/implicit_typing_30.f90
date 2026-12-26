program implicit_typing_30
! A variable that is typed implicitly inside a construct belongs to the
! program unit, so it keeps its value after the construct. GFortran makes it
! local to the arm of a SELECT TYPE or SELECT RANK construct.
integer :: m(2, 2)
m = 1
call type_arms(1, n)
if (n /= 5) error stop
call type_arms(1.0, n)
if (n /= 6) error stop
call rank_arms([1, 2], n)
if (n /= 11) error stop
call rank_arms(m, n)
if (n /= 42) error stop
call nested(1, n)
if (n /= 9) error stop
contains

    subroutine type_arms(x, n)
    class(*), intent(in) :: x
    integer, intent(out) :: n
    select type (x)
    type is (integer)
        kk = 5
    class default
        kk = 6
    end select
    n = kk
    end subroutine

    subroutine rank_arms(a, n)
    integer, intent(in) :: a(..)
    integer, intent(out) :: n
    select rank (a)
    rank (1)
        kk = rank(a) + 10
    rank default
        kk = rank(a) + 40
    end select
    n = kk
    end subroutine

    subroutine nested(x, n)
    class(*), intent(in) :: x
    integer, intent(out) :: n
    associate (y => 4)
        block
            integer :: j
            j = 2
            select type (x)
            type is (integer)
                ii = x + y
                kk = ii + 2*j
            end select
        end block
    end associate
    n = kk
    if (ii /= 5) error stop
    end subroutine

end program
