! An internal procedure calls a dummy procedure of its host that has an
! assumed-shape argument
module pass_array_by_data_24_m
implicit none
contains

    subroutine drive(n, handler, weight, counts, vals)
        integer, intent(in) :: n
        interface
            subroutine handler(i, counts, vals)
                integer, intent(in) :: i
                integer, intent(inout) :: counts(:)
                real, intent(inout) :: vals(:)
            end subroutine
            real function weight(vals)
                real, intent(in) :: vals(:)
            end function
        end interface
        integer, intent(inout) :: counts(:)
        real, intent(inout) :: vals(:)
        call each(n, one)
        call last()
    contains
        subroutine one(i)
            integer, intent(in) :: i
            call handler(i, counts, vals)
        end subroutine
        subroutine last()
            vals(1) = weight(vals)
        end subroutine
    end subroutine

    subroutine each(n, op)
        integer, intent(in) :: n
        interface
            subroutine op(i)
                integer, intent(in) :: i
            end subroutine
        end interface
        integer :: i
        do i = 1, n
            call op(i)
        end do
    end subroutine

    subroutine tally(i, counts, vals)
        integer, intent(in) :: i
        integer, intent(inout) :: counts(:)
        real, intent(inout) :: vals(:)
        counts(size(counts)) = counts(size(counts)) + i
        vals = vals + 0.5
    end subroutine

    real function total(vals)
        real, intent(in) :: vals(:)
        total = sum(vals)
    end function

end module

program pass_array_by_data_24
use pass_array_by_data_24_m, only: drive, tally, total
implicit none
integer :: counts(2)
real :: vals(3)
counts = 0
vals = [1.0, 2.0, 3.0]
call drive(4, tally, total, counts, vals)
if (any(counts /= [0, 10])) error stop 1
if (any(abs(vals - [12.0, 4.0, 5.0]) > 1e-6)) error stop 2
print *, counts, vals
end program
