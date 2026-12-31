module associate_character_component_02_mod
implicit none

type :: item
    integer :: k = 1
    character(6) :: c = "abcdef"
end type

type, extends(item) :: child
    integer :: n = 3
end type

contains

! The component of a polymorphic array
subroutine polymorphic(p)
class(item), intent(inout) :: p(:)
associate (q => p%c)
    if (any(q /= "abcdef")) error stop 6
    q(2) = "q2"
end associate
end subroutine

end module

program associate_character_component_02
! Uses of an associate name for a character component of an array of derived
! type that are wrong in GFortran
use associate_character_component_02_mod
implicit none
type(item) :: a(4)
type(child) :: e(3)

! A section of the associate name as the selector of a nested construct
a%c = ["123456", "234567", "345678", "456789"]
associate (q => a%c)
    associate (r => q(2:3), s => q(4:1:-2))
        if (any(r /= ["234567", "345678"])) error stop 1
        if (any(s /= ["456789", "234567"])) error stop 2
        r(2) = "r2"
        s(2) = "s2"
        if (r(1) /= "s2") error stop 3
    end associate
end associate
if (any(a%c /= ["123456", "s2    ", "r2    ", "456789"])) error stop 4
if (any(a%k /= 1)) error stop 5

! Records of an internal file that are not written keep their values
a%c = "abcdef"
associate (q => a%c)
    write (q, "(i3)") 5, 6
end associate
if (any(a%c /= ["  5   ", "  6   ", "abcdef", "abcdef"])) error stop 9
write (a(2:4)%c, "(i3)") 7
if (any(a%c /= ["  5   ", "  7   ", "abcdef", "abcdef"])) error stop 10

call polymorphic(e)
if (any(e%c /= ["abcdef", "q2    ", "abcdef"])) error stop 7
if (any(e%k /= 1) .or. any(e%n /= 3)) error stop 8
end program
