! A large (> 1 MB) array of a procedure that one DATA statement initializes
! with a few values, assigned at startup, and another one with too many values
! for that, which become static data. Both orders have to keep all the values.
subroutine ext_few_first(r)
    implicit none
    integer, intent(out) :: r(4)
    integer, parameter :: n = 400000
    integer :: a(n)
    data a(3000) /6/
    data a(1:2000) /2000*5/
    r = [a(1), a(2000), a(3000), a(n)]
    a(2000) = a(2000) + 1
end subroutine

subroutine ext_many_first(r)
    implicit none
    integer, intent(out) :: r(4)
    integer, parameter :: n = 400000
    integer :: a(n)
    data a(1:2000) /2000*5/
    data a(3000) /6/
    r = [a(1), a(2000), a(3000), a(n)]
    a(2000) = a(2000) + 1
end subroutine

module data_large_saved_04_m
    implicit none
contains
    subroutine mod_few_first(r)
        integer, intent(out) :: r(4)
        integer, parameter :: n = 400000
        integer :: a(n)
        data a(3000) /6/
        data a(1:2000) /2000*5/
        r = [a(1), a(2000), a(3000), a(n)]
        a(2000) = a(2000) + 1
    end subroutine
end module

program data_large_saved_04
    use data_large_saved_04_m, only: mod_few_first
    implicit none
    interface
        subroutine ext_few_first(r)
            integer, intent(out) :: r(4)
        end subroutine
        subroutine ext_many_first(r)
            integer, intent(out) :: r(4)
        end subroutine
    end interface
    integer :: r(4), k

    do k = 0, 1
        call ext_few_first(r)
        if (any(r /= [5, 5 + k, 6, 0])) error stop 1
        call ext_many_first(r)
        if (any(r /= [5, 5 + k, 6, 0])) error stop 2
        call mod_few_first(r)
        if (any(r /= [5, 5 + k, 6, 0])) error stop 3
        call int_few_first(r)
        if (any(r /= [5, 5 + k, 6, 0])) error stop 4
    end do

contains

    subroutine int_few_first(r)
        integer, intent(out) :: r(4)
        integer, parameter :: n = 400000
        integer :: a(n)
        data a(3000) /6/
        data a(1:2000) /2000*5/
        r = [a(1), a(2000), a(3000), a(n)]
        a(2000) = a(2000) + 1
    end subroutine
end program
