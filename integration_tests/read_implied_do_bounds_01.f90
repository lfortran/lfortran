! Unformatted and list-directed READ with (a(i), i=1,n), whose subscripts are
! checked: loops that do not run, items that were not read, and with
! --legacy-array-sections a dummy array with the last dimension 1
program read_implied_do_bounds_01
implicit none
integer :: u, i, n, stat, a(4), b(2:4)
open(newunit=u, status="scratch", form="unformatted")
write(u) 1, 2, 3, 4
write(u) 0, 7
write(u) 3, 5, 6, 7
write(u) 100
rewind(u)
a = 0
call read_legacy(u, 4, a)
if (any(a /= [1, 2, 3, 4])) error stop
! the loop does not run
i = 0
read(u) n, (a(i), i=9,8+n), a(1)
if (n /= 0 .or. i /= 9 .or. any(a /= [7, 2, 3, 4])) error stop
read(u) n, (b(i), i=2,n+1)
if (any(b /= [5, 6, 7]) .or. i /= 5) error stop
close(u)
! the item that gives the bound is not read
open(newunit=u, status="scratch")
write(u, "(a)") "x 1 2", "2 8 9"
rewind(u)
n = 100
read(u, *, iostat=stat) n, (a(i), i=1,n)
if (stat <= 0 .or. any(a /= [7, 2, 3, 4])) error stop
read(u, *) n, (a(i), i=1,n)
if (any(a /= [8, 9, 3, 4])) error stop
close(u)
contains
    subroutine read_legacy(u, n, a)
        integer, intent(in) :: u, n
        integer, intent(inout) :: a(1)
        integer :: i
        read(u) (a(i), i=1,n)
    end subroutine
end program
