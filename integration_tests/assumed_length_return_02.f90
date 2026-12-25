! Every form of a character length in the prefix of a function
module assumed_length_return_02_m
implicit none
contains
character(len=:, kind=1) function later(n)
    allocatable :: later
    integer, intent(in) :: n
    later = repeat('w', n)
end function
character(5, 1) function positional()
    positional = 'cedar tree'
end function
character(kind=1, len=6) function swapped()
    swapped = 'willow tree'
end function
character(4, kind=1) function mixed()
    mixed = 'pine tree'
end function
end module

program assumed_length_return_02
use assumed_length_return_02_m
implicit none
character(7) :: word
character(9), external :: star, both, reversed
character(3), external :: tag
character(20) :: line

word = ' maple '
if (tag(word) /= 'map') error stop
word = tag(word)
if (word /= 'map') error stop
if (star(2) /= '2 maples ') error stop
if (both() /= 'birch bar') error stop
if (reversed() /= 'elm') error stop
write(line, '(5a)') '<', star(4), '|', tag('oak wood'), '>'
if (line /= '<4 maples |oak>') error stop

if (len(positional()) /= 5 .or. positional() /= 'cedar') error stop
if (len(swapped()) /= 6 .or. swapped() /= 'willow') error stop
if (len(mixed()) /= 4 .or. mixed() /= 'pine') error stop
if (len(later(3)) /= 3 .or. later(3) /= 'www') error stop
print *, line
end program

character*(*) function star(n)
implicit none
integer, intent(in) :: n
if (len(star) /= 9) error stop
write(star, '(i1, a)') n, ' maples'
end function

character*(*) function tag(text)
implicit none
character*(*), intent(in) :: text
integer :: first
first = verify(text, ' ')
tag = text(first:)
end function

character(len=*, kind=1) function both()
implicit none
both = 'birch bark'
end function

character(kind=1, len=*) function reversed()
implicit none
reversed = 'elm'
end function
