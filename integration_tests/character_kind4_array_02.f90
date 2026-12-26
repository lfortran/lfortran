! Constant expressions with arrays of character(kind=4): concatenation, implied
! DO, substrings, RESHAPE with PAD= and ORDER=, and TRANSFER.
program character_kind4_array_02
implicit none
integer, parameter :: ck = selected_char_kind('ISO_10646')
character(2, ck), parameter :: a(3) = [ck_'ab', ck_'cd', ck_'ef']
character(2, ck), parameter :: b(3) = [ck_'uv', ck_'wx', ck_'yz']
integer :: k
character(4, ck), parameter :: both(3) = a//b
character(3, ck), parameter :: right(3) = a//ck_'!'
character(3, ck), parameter :: left(3) = char(945, ck)//a
character(2, ck), parameter :: down(3) = [(a(k), k = 3, 1, -1)]
character(3, ck), parameter :: padded(2) = [character(3, ck) :: ck_'g', char(8364, ck)//ck_'hij']
character(2, ck), parameter :: grid(2, 2) = reshape(a, [2, 2], pad=b, order=[2, 1])
character(2, ck), parameter :: back(2) = transfer([97_4, 98_4, 945_4, 100_4], [ck_'  '])

do k = 1, 3
    call check(both(k), [iachar('a') + 2*k - 2, iachar('a') + 2*k - 1, &
        iachar('u') + 2*k - 2, iachar('u') + 2*k - 1])
    call check(right(k), [iachar('a') + 2*k - 2, iachar('a') + 2*k - 1, iachar('!')])
    call check(left(k), [945, iachar('a') + 2*k - 2, iachar('a') + 2*k - 1])
    call check(down(k), [iachar('e') - 2*k + 2, iachar('f') - 2*k + 2])
end do
do k = 1, 2
    call check(grid(k, 1), [iachar('a') + 4*k - 4, iachar('b') + 4*k - 4])
end do
call check(padded(1), [iachar('g'), 32, 32])
call check(padded(2), [8364, iachar('h'), iachar('i')])
call check(back(1), [97, 98])
call check(back(2), [945, 100])
call check(grid(1, 2), [iachar('c'), iachar('d')])
call check(grid(2, 2), [iachar('u'), iachar('v')])
contains

subroutine check(s, expected)
character(*, ck), intent(in) :: s
integer, intent(in) :: expected(:)
integer :: i
if (len(s) /= size(expected)) error stop
do i = 1, len(s)
    if (ichar(s(i:i)) /= expected(i)) error stop
end do
end subroutine
end program
