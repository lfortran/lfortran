program component_array_substring_01
! The substring (k:k), with the same variable as both bounds, of a character
! component of an array of derived type is an array, as any other substring
implicit none
type :: label
    integer :: id = 0
    character(len=6) :: text = "uvwxyz"
end type
type(label) :: grid(3, 2)
type(label), allocatable :: list(:)
character(len=1) :: letters(3)
integer :: j, k

do k = 2, 3
    grid(1:2, 2)%text(k:k) = "-"
end do
if (any(grid(:, 1)%text /= "uvwxyz")) error stop 1
if (any(grid(1:2, 2)%text /= "u--xyz")) error stop 2
if (grid(3, 2)%text /= "uvwxyz") error stop 3

allocate(list(4))
j = 6
list%text(j:j) = "Z"
if (any(list%text /= "uvwxyZ")) error stop 4
list(2)%text(j:j) = "2"
list(4:3:-1)%text(j:j) = ["4", "3"]
if (list(1)%text /= "uvwxyZ") error stop 5
if (list(2)%text /= "uvwxy2") error stop 6
if (list(3)%text /= "uvwxy3") error stop 7
if (list(4)%text /= "uvwxy4") error stop 8

letters = list(2:4)%text(j:j)
if (any(letters /= ["2", "3", "4"])) error stop 9
if (count(list%text(j:j) == "3") /= 1) error stop 10
k = 4
if (size(grid(:, 2)%text(k:k)) /= 3) error stop 11
if (any(shape(grid%text(k:k)) /= [3, 2])) error stop 12

grid(2:3, 1)%text(j:j) = grid(1:2, 2)%text(k:k)
if (any(grid(:, 1)%text /= ["uvwxyz", "uvwxyx", "uvwxyx"])) error stop 13
deallocate(list)
print *, "ok"
end program
