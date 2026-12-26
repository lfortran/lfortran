! READ without a format into scalars, arrays and loops over arrays of several
! kinds of one type, which can use the same function of the runtime library.
program read_array_kinds_01
implicit none
logical(1) :: tiny(3), grid(3, 2)
logical(2) :: small(2)
logical :: plain(3)
logical(8) :: large(2)
integer(1) :: bytes(3)
integer(2) :: words(2)
integer :: u, i, whole(3)
character(60) :: record

open(newunit=u, status="scratch")
write(u, *) .true., .false., .true., .false., .true.
write(u, *) .false., .true., .true., .true., .false.
rewind(u)
read(u, *) tiny, small
read(u, *) (plain(i), i=1,3), (large(i), i=1,2)
close(u)
call check()

open(newunit=u, status="scratch", form="unformatted")
write(u) tiny, large, plain, small
rewind(u)
call clear()
read(u) (tiny(i), i=1,3), large, (plain(i), i=1,3), small
close(u)
call check()

record = "T F T F T F T T T F 7 8 9 -300 400"
call clear()
read(record, *) tiny, (small(i), i=1,2), plain, large, bytes, words
call check()
if (any(bytes /= [7, 8, 9]) .or. any(words /= [-300, 400])) error stop
bytes = 0; words = 0
read(record(20:), *) (bytes(i), i=1,3), (words(i), i=1,2)
if (any(bytes /= [7, 8, 9]) .or. any(words /= [-300, 400])) error stop

! Scalars and an array of rank 2
open(newunit=u, status="scratch", form="unformatted")
write(u) .true._1, .true._8, reshape([.true._1, .false._1, .false._1, .true._1], [2, 2]), .true.
rewind(u)
call clear()
grid = .false.
read(u) tiny(1), large(2), grid(1:2, :), plain(1)
close(u)
if (.not. (tiny(1) .and. large(2) .and. plain(1))) error stop
if (any(reshape(grid(1:2, :), [4]) .neqv. [.true., .false., .false., .true.])) error stop
record = "F, T, F, , F"
call clear()
read(record, *) plain(1), tiny(1), small(1), large(1), small(2)
if (plain(1) .or. .not. tiny(1) .or. small(1) .or. large(1) .or. small(2)) error stop

! A record that is too short: the elements in it are defined
open(newunit=u, status="scratch", form="unformatted")
write(u) 4, 5
write(u) .true._1, .false._1
rewind(u)
whole = 0
read(u, iostat=i) whole
if (i == 0 .or. any(whole /= [4, 5, 0])) error stop
tiny = [.false., .true., .true.]
read(u, iostat=i) tiny(3:1:-1)
if (i == 0 .or. any(tiny .neqv. [.false., .false., .true.])) error stop
close(u)
print *, "ok"

contains
    subroutine clear()
        tiny = .false.; small = .true.; plain = .true.; large = .false.
    end subroutine
    subroutine check()
        if (any(tiny .neqv. [.true., .false., .true.])) error stop
        if (any(small .neqv. [.false., .true.])) error stop
        if (any(plain .neqv. [.false., .true., .true.])) error stop
        if (any(large .neqv. [.true., .false.])) error stop
    end subroutine
end program
