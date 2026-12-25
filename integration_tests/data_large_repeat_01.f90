! Large repeated DATA initializers (literal, parameter, multi-run, and
! multi-object) stay O(runs) in compile-time memory and initialize accurately
! at runtime without static .data bloat.
program data_large_repeat_01
implicit none
integer, parameter :: n = 2000000
integer, parameter :: half = n / 2
integer :: lit_ones(n)
integer :: param_twos(n)
integer :: runs(n)
integer :: pair_a(half), pair_b(half)
real(8) :: r_runs(half)
integer :: small(5)

data lit_ones /2000000*1/
data param_twos /n*2/
data runs /1000000*3, 500000*4, 500000*5/
data pair_a, pair_b /1000000*6, 1000000*7/
data r_runs /500000*1.5d0, 500000*-2.25d0/
data small /10, 2*20, 2*30/

if (lit_ones(1) /= 1 .or. lit_ones(half) /= 1 .or. lit_ones(n) /= 1) error stop 1
if (param_twos(1) /= 2 .or. param_twos(half) /= 2 .or. param_twos(n) /= 2) error stop 2
if (runs(1) /= 3 .or. runs(1000000) /= 3) error stop 3
if (runs(1000001) /= 4 .or. runs(1500000) /= 4) error stop 4
if (runs(1500001) /= 5 .or. runs(n) /= 5) error stop 5
if (pair_a(1) /= 6 .or. pair_a(half) /= 6) error stop 6
if (pair_b(1) /= 7 .or. pair_b(half) /= 7) error stop 7
if (r_runs(1) /= 1.5d0 .or. r_runs(500000) /= 1.5d0) error stop 8
if (r_runs(500001) /= -2.25d0 .or. r_runs(half) /= -2.25d0) error stop 9
if (any(small /= [10, 20, 20, 30, 30])) error stop 10
end program
