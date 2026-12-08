program inquire_23
! INQUIRE of a file that does not exist and of a unit that is not
! connected, with logical, integer and character specifiers.
implicit none
logical :: ex, op
logical(8) :: ex8
integer :: ios, num
integer(8) :: sz, rl8
integer(2) :: rl2
character(len=9) :: frm, acc

ex = .true.
inquire(file="inquire_23_missing.txt", exist=ex)
if (ex) error stop 1

ex8 = .true.
op = .true.
num = 0
ios = 5
sz = 0
inquire(file="inquire_23_missing.txt", exist=ex8, opened=op, number=num, &
    iostat=ios, size=sz)
if (ex8) error stop 2
if (op) error stop 3
if (num /= -1) error stop 4
if (ios /= 0) error stop 5
if (sz /= -1) error stop 6

op = .true.
num = 0
ios = 5
inquire(unit=73, opened=op, number=num, iostat=ios, form=frm, access=acc)
if (op) error stop 7
if (num /= -1) error stop 8
if (ios /= 0) error stop 9
if (frm /= "UNDEFINED") error stop 10
if (acc /= "UNDEFINED") error stop 11

! RECL= of another kind than the runtime's integer(4)
rl8 = 7
rl2 = 7
inquire(unit=73, recl=rl8)
if (rl8 /= -1) error stop 14
inquire(file="inquire_23_missing.txt", recl=rl2)
if (rl2 /= -1) error stop 15

call check_missing("inquire_23_missing.txt", ex, num)
if (ex) error stop 12
if (num /= -1) error stop 13

print *, "ok"

contains

    subroutine check_missing(fname, exists, unit_number)
    character(len=*), intent(in) :: fname
    logical, intent(out) :: exists
    integer, intent(out) :: unit_number
    exists = .true.
    unit_number = 0
    inquire(file=fname, exist=exists, number=unit_number)
    end subroutine

end program
