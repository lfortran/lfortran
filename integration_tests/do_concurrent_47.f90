program do_concurrent_47
! `reduce` with the bitwise intrinsics.
implicit none
integer, parameter :: n = 4096
integer :: i, band, bor, bxor, eband, ebor, ebxor
integer :: a(n)

do i = 1, n
    a(i) = ior(ishft(1, 20), i)
end do
eband = a(1)
ebor = 0
ebxor = 0
do i = 1, n
    eband = iand(eband, a(i))
    ebor = ior(ebor, a(i))
    ebxor = ieor(ebxor, a(i))
end do

band = a(1)
do concurrent (i = 1:n) reduce(iand:band)
    band = iand(band, a(i))
end do
bor = 0
do concurrent (i = 1:n) reduce(ior:bor)
    bor = ior(bor, a(i))
end do
bxor = 0
do concurrent (i = 1:n) reduce(ieor:bxor)
    bxor = ieor(bxor, a(i))
end do
print *, band, bor, bxor
if (band /= eband) error stop
if (bor /= ebor) error stop
if (bxor /= ebxor) error stop
end program
