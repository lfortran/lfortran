! An interface body describes a dummy procedure only by EXTERNAL or by
! PROCEDURE(type), while the definition of the procedure gives the dummy an
! explicit interface.
program external_46
    implicit none
    interface
        subroutine tabulate(rule, k, table)
            implicit none
            procedure(real(8)) :: rule
            integer, intent(in) :: k
            real(8), intent(out) :: table(:)
        end subroutine
        integer function count_hits(pick, limit)
            implicit none
            external :: pick
            logical :: pick
            integer, intent(in) :: limit
        end function
        subroutine repeat_step(step, times, total)
            implicit none
            external :: step
            integer, intent(in) :: times
            integer, intent(inout) :: total
        end subroutine
        real(8) function scaled_sum(values, scale)
            implicit none
            real(8), intent(in) :: values(:)
            integer, intent(in) :: scale
        end function
        logical function is_odd(m)
            implicit none
            integer, intent(in) :: m
        end function
    end interface
    logical, external :: is_big
    external :: add_five
    real(8) :: table(3)
    integer :: total

    call tabulate(scaled_sum, 2, table)
    if (any(abs(table - [2.0d0, 6.0d0, 12.0d0]) > 1d-12)) error stop 1

    if (count_hits(is_odd, 9) /= 5) error stop 2
    if (count_hits(is_big, 9) /= 3) error stop 3

    total = 1
    call repeat_step(add_five, 4, total)
    if (total /= 21) error stop 4
end program

subroutine tabulate(rule, k, table)
    implicit none
    interface
        real(8) function rule(values, scale)
            implicit none
            real(8), intent(in) :: values(:)
            integer, intent(in) :: scale
        end function
    end interface
    integer, intent(in) :: k
    real(8), intent(out) :: table(:)
    real(8) :: numbers(size(table))
    integer :: i
    do i = 1, size(table)
        numbers(i) = i
        table(i) = rule(numbers(:i), k)
    end do
end subroutine

integer function count_hits(pick, limit)
    implicit none
    interface
        logical function pick(m)
            implicit none
            integer, intent(in) :: m
        end function
    end interface
    integer, intent(in) :: limit
    integer :: m
    count_hits = 0
    do m = 1, limit
        if (pick(m)) count_hits = count_hits + 1
    end do
end function

subroutine repeat_step(step, times, total)
    implicit none
    interface
        subroutine step(n)
            implicit none
            integer, intent(inout) :: n
        end subroutine
    end interface
    integer, intent(in) :: times
    integer, intent(inout) :: total
    integer :: i
    do i = 1, times
        call step(total)
    end do
end subroutine

real(8) function scaled_sum(values, scale)
    implicit none
    real(8), intent(in) :: values(:)
    integer, intent(in) :: scale
    scaled_sum = scale * sum(values)
end function

logical function is_odd(m)
    implicit none
    integer, intent(in) :: m
    is_odd = mod(m, 2) == 1
end function

logical function is_big(m)
    implicit none
    integer, intent(in) :: m
    is_big = m > 6
end function

subroutine add_five(n)
    implicit none
    integer, intent(inout) :: n
    n = n + 5
end subroutine
