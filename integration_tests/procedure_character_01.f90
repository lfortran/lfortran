module procedure_character_01_mod
! procedure(character) declares functions with a result of length 1 (#12924)
implicit none

type :: holder
    procedure(character), pointer, nopass :: p => null()
end type

contains

    character function letter(n)
        integer, intent(in) :: n
        letter = achar(64 + n)
    end function

    character(len=1) function digit(n)
        integer, intent(in) :: n
        digit = achar(48 + n)
    end function

    subroutine call_dummy(f, n, c)
        procedure(character) :: f
        integer, intent(in) :: n
        character(3), intent(out) :: c
        c = f(n)
    end subroutine

    subroutine call_pointer(p, n, c)
        procedure(character), pointer, intent(in) :: p
        integer, intent(in) :: n
        character(3), intent(out) :: c
        c = p(n)
    end subroutine

    subroutine forward(f, n, c)
        procedure(character) :: f
        integer, intent(in) :: n
        character(3), intent(out) :: c
        call call_dummy(f, n, c)
    end subroutine

end module

program procedure_character_01
use procedure_character_01_mod
implicit none
procedure(character), pointer :: q
procedure(character(1)), pointer :: q1
type(holder) :: h
character(3) :: c
integer :: i

q => letter
if (q(2) /= "B") error stop 1
if (len(q(2)) /= 1) error stop 2
if (q(1) // q(2) // q(3) // "|" /= "ABC|") error stop 3

call call_dummy(letter, 4, c)
if (c /= "D  ") error stop 4
call call_dummy(q, 5, c)
if (c /= "E  ") error stop 5
call forward(digit, 6, c)
if (c /= "6  ") error stop 6

call call_pointer(q, 7, c)
if (c /= "G  ") error stop 7
q1 => digit
call call_pointer(q1, 8, c)
if (c /= "8  ") error stop 8

h%p => digit
do i = 0, 9
    if (h%p(i) /= achar(48 + i)) error stop 9
end do
q => h%p
if (q(3) /= "3") error stop 10
end program
