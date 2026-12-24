! DATA gives a variable in a common block its value once, before the program
! starts, not whenever the procedure is called.
subroutine step(first, k)
logical first
common /counts/ kount, list(3), matrix(2, 2), x
common /names/ word, pair(2)
character(4) word, pair
data kount /12345/, list /1, 2, 3/, matrix /4*7/, x /1.5/
data word /'ab'/, (pair(j), j = 1, 2) /'x', 'y'/, y /2.5/
if (first) then
    if (kount /= 12345 .or. any(list /= [1, 2, 3]) .or. any(matrix /= 7)) error stop
    if (x /= 1.5 .or. y /= 2.5) error stop
    if (word /= 'ab' .or. pair(1) /= 'x' .or. pair(2) /= 'y') error stop
else
    if (kount /= 12346 .or. any(list /= [1, 5, 3])) error stop
    if (matrix(1, 2) /= 9 .or. matrix(2, 2) /= 7) error stop
    if (x /= 2.5 .or. y /= 3.5) error stop
    if (word /= 'abc' .or. pair(1) /= 'x' .or. pair(2) /= 'q') error stop
end if
kount = kount + 1
list(2) = 5
matrix(1, 2) = 9
x = x + 1
y = y + 1
word(3:3) = 'c'
pair(2) = 'q'
k = kount
end subroutine

program common_data_01
common /counts/ kount
if (kount /= 12345) error stop
call step(.true., k)
if (k /= 12346 .or. kount /= 12346) error stop
call step(.false., k)
if (k /= 12347 .or. kount /= 12347) error stop
end program
