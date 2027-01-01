! Character variables passed to numeric dummies of external procedures: the
! address of the characters is passed, as when the procedure is in another file
! (no EXTERNAL statement: with it the calls were accepted already)
program implicit_argument_casting_character_01
implicit none
character(16) :: label
character(8) :: back, names(2)
character(:), allocatable :: text
integer :: words(4), n
integer :: checksum

label = "abcdefghijklmnop"
words = 0
call pack_words(label, 4, words)
if (any(words /= transfer(label, words))) error stop 1

! A substring, an array, an element, and an allocatable variable
words = 0
call pack_words(label(5:12), 2, words)
if (any(words /= [transfer("efghijkl", [1, 1]), 0, 0])) error stop 2
names = ["12345678", "ABCDEFGH"]
call pack_words(names, 4, words)
if (any(words /= transfer(names, words))) error stop 3
call pack_words(names(2), 2, words)
if (any(words(1:2) /= transfer(names(2), [1, 1]))) error stop 4
text = "qrstuvwx"
call pack_words(text, 2, words)
if (any(words(1:2) /= transfer(text, [1, 1]))) error stop 5

! The callee defines the variable
words = transfer(label, words)
call unpack_words(back, 2, words)
if (back /= "abcdefgh") error stop 6
call unpack_words(label(9:16), 2, words)
if (label /= "abcdefghabcdefgh") error stop 7

! Together with a character dummy of constant length, and in a function
back = "--------"
call scaled_copy("wxyz", names(1), back, n)
if (back(1:4) /= "wxyz" .or. back(5:8) /= "5678") error stop 8
if (n /= 4) error stop 9
if (checksum(names(1), 2) /= checksum(transfer(names(1), [1, 1]), 2)) error stop 10
if (checksum(names(1), 2) == checksum(names(2), 2)) error stop 11
end program

subroutine pack_words(a, n, w)
implicit none
integer :: n, i
real :: a(*)
integer :: w(*)
do i = 1, n
    w(i) = transfer(a(i), 1)
end do
end subroutine

subroutine unpack_words(a, n, w)
implicit none
integer :: n, i, a(*), w(*)
do i = 1, n
    a(i) = w(i)
end do
end subroutine

subroutine scaled_copy(key, from, to, n)
implicit none
character(4) :: key
integer :: from(2), to(2), n
to(1) = transfer(key, 1)
to(2) = from(2)
n = len(key)
end subroutine

integer function checksum(a, n)
implicit none
integer :: n, a(n), i
checksum = 0
do i = 1, n
    checksum = ieor(ishft(checksum, 1), a(i))
end do
end function
