! TRANSFER to a character array whose length is not a constant: the size of the
! result follows from the run-time length of MOLD.
module transfer_char_mold_02_mod
implicit none
contains

! A tape of single letters is cut into pieces; its size is an argument
subroutine cut(tape, n, pieces)
integer, intent(in) :: n
character, intent(in) :: tape(n)
character(len=*), allocatable, intent(inout) :: pieces(:)
character :: mirror(n)
if (size(transfer(tape, pieces)) /= size(pieces)) error stop 1
pieces = transfer(tape, pieces)
mirror = tape(n:1:-1)
if (size(transfer(mirror(n:1:-1), pieces)) /= size(pieces)) error stop 14
pieces = transfer(mirror, pieces)
end subroutine

subroutine explicit_length(q, n)
integer, intent(in) :: n
character(len=n), intent(inout) :: q(2)
integer(4) :: c(n/2)
c = transfer("abcdefgh", c)
if (size(transfer(c, q)) /= 2) error stop 2
q = transfer(c, q)
end subroutine

subroutine assumed_shape(c, q)
integer(4), intent(in) :: c(:)
character(len=*), intent(out) :: q(:)
if (size(transfer(c, q)) /= size(q)) error stop 3
q = transfer(c, q)
end subroutine

subroutine scalar_source(s, m)
character(len=*), intent(in) :: s
character(len=*), intent(in) :: m(:)
if (size(transfer(s, m)) /= (len(s) + len(m) - 1)/len(m)) error stop 4
if (size(transfer(1.0_8, m)) /= (8 + len(m) - 1)/len(m)) error stop 5
end subroutine
end module

program transfer_char_mold_02
use transfer_char_mold_02_mod
implicit none
character(len=11), allocatable :: parts(:)
character :: letters(990)
character(len=4) :: w(2)
character(len=8) :: u(3)
character(len=:), allocatable :: d(:)
integer(4) :: k(6)
integer :: i, j
do i = 1, size(letters)
    letters(i) = achar(65 + mod(7*i, 26))
end do
allocate(parts(90))
call cut(letters, size(letters), parts)
! the pieces of the mirrored tape
do i = 1, size(parts)
    do j = 1, len(parts)
        if (parts(i)(j:j) /= letters(991 - 11*(i-1) - j)) error stop 6
    end do
end do
call explicit_length(w, 4)
if (any(w /= ["abcd", "efgh"])) error stop 7
k = transfer("ABCDEFGHIJKLMNOPQRSTUVWX", k)
call assumed_shape(k, u)
if (any(u /= ["ABCDEFGH", "IJKLMNOP", "QRSTUVWX"])) error stop 8
call scalar_source("abcdefg", w)
call scalar_source("abc", u)
allocate(character(len=8) :: d(1))
if (size(transfer("abc", d)) /= 1) error stop 9
if (size(transfer(k, d)) /= 3) error stop 10
u = ""
u = transfer(k, d)
if (any(u /= ["ABCDEFGH", "IJKLMNOP", "QRSTUVWX"])) error stop 11
deallocate(d)
allocate(character(len=8) :: d(3))
d = transfer(k, d)
if (size(d) /= 3 .or. len(d) /= 8) error stop 12
if (any(d /= u)) error stop 13
print *, "ok"
end program
