program data_main_program_01
! DATA in the main program gives initial values: they are there before the
! first executable statement, and a DATA statement after an assignment does
! not undo it.
implicit none
type :: point
    integer :: k
    real :: x
end type
type :: item
    character(3) :: name
    integer :: n
end type
integer, parameter :: n = 300000
integer :: i, j, passes
integer :: scalar, whole(4), runs(4), element(4), section(6), loop(6)
integer :: matrix(2, 3), shifted(-1:2), twice(6), rest(4), in_if(3)
real(8) :: odd(6)
complex :: z(3)
logical :: flags(4)
character(3) :: word, words(4), loop_words(4)
character(6) :: parts
type(point) :: p, points(3), loop_points(4)
type(item) :: items(3)
integer :: eq_a(4), eq_b(4), eq_c(4), eq_d(4), eq_e(4), eq_f(4)
integer :: in_common, common_array(4)
integer :: large(n), large_runs(n), large_loop(n), large_elements(n)
equivalence (eq_a, eq_b), (eq_c, eq_d), (eq_e, eq_f)
common /data_main_program_01_block/ in_common, common_array

if (scalar /= 3) error stop 1
if (any(loop /= [1, 1, 2, 2, 2, 3])) error stop 2
if (any(odd(1:5:2) /= 1.5d0)) error stop 3
if (any(loop_words /= ["ab ", "ab ", "cde", "cde"])) error stop 4
if (any(loop_points%k /= [1, 1, 3, 3])) error stop 5
if (any(large(n-1:) /= 3)) error stop 6
if (any(large_loop(1999:2000) /= 5)) error stop 7
if (any(eq_b /= 6)) error stop 8
if (any(common_array /= 8)) error stop 9
if (any(eq_e /= [3, 3, 5, 5])) error stop 44

scalar = 7
whole(1) = 7
runs(2) = 7
element(2) = 7
section(3) = 7
loop(3) = 7
matrix(2, 2) = 7
shifted(-1) = 7
twice(4) = 7
rest(1) = 7
in_if(2) = 7
odd(3) = 7
z(2) = (7., 8.)
flags(1) = .false.
word = "xyz"
words(2) = "xyz"
loop_words(3) = "xyz"
parts(1:1) = "z"
p%k = 7
points(2)%k = 7
loop_points(3) = point(7, 8.)
items(2)%name = "xyz"
eq_b(1) = 7
eq_d(4) = 7
eq_f(2) = 7
in_common = 7
common_array(2) = 7
large(1) = 7
large_runs(2) = 7
large_loop(3) = 7
large_elements(5) = 7

data scalar /3/, whole /4*3/, runs /2*4, 2*5/
data element(2), element(4) /3, 4/, section(2:4) /3*3/, section(5:6) /4, 5/
data (loop(i), i = 1, 6) /2*1, 3*2, 3/
data ((matrix(i, j), i = 1, 2), j = 1, 3) /3*1, 3*2/
data shifted(-1), shifted(0:2) /1, 3*2/
data twice(1:3) /3*1/
data twice(4:6) /3*2/
data rest(2) /4/
data (odd(i), i = 1, 6, 2) /3*1.5d0/
data z /3*(1., 2.)/, flags /4*.true./
data word /"ab"/, words /2*"ab", 2*"cdef"/
data (loop_words(i), i = 1, 4) /2*"ab", 2*"cdef"/
data parts(1:3) /"abc"/, parts(4:6) /"def"/
data p /point(1, 2.)/, points /3*point(1, 2.)/
data (loop_points(i), i = 1, 4) /2*point(1, 2.), 2*point(3, 4.)/
data items /2*item("ab", 1), item("cd", 2)/
data eq_a /4*6/, (eq_c(i), i = 1, 4) /4*6/
data eq_e(1:2) /2*3/, eq_f(3:4) /2*5/
data in_common /8/, (common_array(i), i = 1, 4) /4*8/
data large /n*3/, large_runs /1000*4, 299000*5/
data (large_loop(i), i = 1, 2000) /2000*5/
data large_elements(5), large_elements(n) /3, 4/

if (scalar /= 7) error stop 10
if (any(whole /= [7, 3, 3, 3])) error stop 11
if (any(runs /= [4, 7, 5, 5])) error stop 12
if (element(2) /= 7 .or. element(4) /= 4) error stop 13
if (any(section(2:) /= [3, 7, 3, 4, 5])) error stop 14
if (any(loop /= [1, 1, 7, 2, 2, 3])) error stop 15
if (any(matrix /= reshape([1, 1, 1, 7, 2, 2], [2, 3]))) error stop 16
if (any(shifted /= [7, 2, 2, 2])) error stop 17
if (any(twice /= [1, 1, 1, 7, 2, 2])) error stop 18
if (rest(1) /= 7 .or. rest(2) /= 4) error stop 19
if (odd(1) /= 1.5d0 .or. odd(3) /= 7 .or. odd(5) /= 1.5d0) error stop 20
if (z(1) /= (1., 2.) .or. z(2) /= (7., 8.)) error stop 21
if (flags(1) .or. .not. all(flags(2:))) error stop 22
if (word /= "xyz") error stop 23
if (any(words /= ["ab ", "xyz", "cde", "cde"])) error stop 24
if (any(loop_words /= ["ab ", "ab ", "xyz", "cde"])) error stop 25
if (parts /= "zbcdef") error stop 26
if (p%k /= 7 .or. p%x /= 2.) error stop 27
if (any(points%k /= [1, 7, 1]) .or. any(points%x /= 2.)) error stop 28
if (any(loop_points%k /= [1, 1, 7, 3])) error stop 29
if (any(items%n /= [1, 1, 2])) error stop 30
if (items(1)%name /= "ab" .or. items(2)%name /= "xyz") error stop 31
if (any(eq_a /= [7, 6, 6, 6])) error stop 32
if (any(eq_c /= [6, 6, 6, 7])) error stop 33
if (any(eq_f /= [3, 7, 5, 5])) error stop 45
if (in_common /= 7 .or. any(common_array /= [8, 7, 8, 8])) error stop 34
if (large(1) /= 7 .or. any(large(2:) /= 3)) error stop 35
if (large_runs(1) /= 4 .or. large_runs(2) /= 7) error stop 36
if (any(large_runs(3:1000) /= 4) .or. any(large_runs(1001:) /= 5)) error stop 37
if (large_loop(3) /= 7 .or. any(large_loop(4:2000) /= 5)) error stop 38
if (large_elements(5) /= 7 .or. large_elements(n) /= 4) error stop 39

! DATA in a loop and in a branch that is not taken
passes = 0
10 continue
passes = passes + 1
if (passes > 5) then
    data in_if /3*2/
end if
if (any(in_if /= [2, 6 + passes, 2])) error stop 40
in_if(2) = in_if(2) + 1
if (passes < 3) goto 10

call change()
if (any(whole /= [8, 3, 3, 3])) error stop 41
if (any(words /= ["new", "xyz", "cde", "cde"])) error stop 42
print *, "PASS"

contains

    subroutine change()
        if (any(whole /= [7, 3, 3, 3])) error stop 43
        whole(1) = 8
        words(1) = "new"
    end subroutine

end program
