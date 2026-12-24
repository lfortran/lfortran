! A dummy procedure declared by PROCEDURE(type) is passed on to a dummy that is
! declared by EXTERNAL or has an explicit interface (#12929).
module external_50_m
    implicit none
contains
    real(8) function doubled(rate, hours)
        procedure(real(8)) :: rate
        real(8), intent(in) :: hours
        doubled = 2 * single(rate, hours)
    end function

    real(8) function single(rate, hours)
        real(8), external :: rate
        real(8), intent(in) :: hours
        single = rate(hours)
    end function
end module

subroutine relay(count_of, total)
    implicit none
    procedure(integer) :: count_of
    interface
        subroutine add_up(count_of, total)
            implicit none
            integer, external :: count_of
            integer, intent(out) :: total
        end subroutine
    end interface
    integer, intent(out) :: total
    call add_up(count_of, total)
end subroutine

subroutine relay_optional(count_of, total)
    implicit none
    integer, external, optional :: count_of
    interface
        subroutine add_up(count_of, total)
            implicit none
            integer, external :: count_of
            integer, intent(out) :: total
        end subroutine
    end interface
    integer, intent(out) :: total
    total = -1
    if (present(count_of)) call add_up(count_of, total)
end subroutine

subroutine add_up(count_of, total)
    implicit none
    interface
        integer function count_of(shelf)
            implicit none
            integer, intent(in) :: shelf
        end function
    end interface
    integer, intent(out) :: total
    total = count_of(1) + count_of(5)
end subroutine

real(8) function hourly(hours)
    implicit none
    real(8), intent(in) :: hours
    hourly = 12.5d0 * hours
end function

integer function books(shelf)
    implicit none
    integer, intent(in) :: shelf
    books = 7 * shelf + 1
end function

program external_50
    use external_50_m
    implicit none
    interface
        subroutine relay_optional(count_of, total)
            implicit none
            integer, external, optional :: count_of
            integer, intent(out) :: total
        end subroutine
    end interface
    real(8), external :: hourly
    integer, external :: books
    integer :: total

    if (abs(doubled(hourly, 4.0d0) - 100.0d0) > 1d-12) error stop 1
    call relay(books, total)
    if (total /= 44) error stop 2
    call relay_optional(books, total)
    if (total /= 44) error stop 3
    call relay_optional(total=total)
    if (total /= -1) error stop 4
end program
