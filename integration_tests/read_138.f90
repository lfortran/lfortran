program read_138
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64
    implicit none

    integer(int8) :: v8
    integer(int16) :: v16
    integer(int32) :: v32, arr32(2)
    integer(int64) :: v64, arr64(2)
    integer :: ios
    character(len=64) :: s

    ! --- List-directed internal reads: overflow must give positive iostat ---
    s = '128'
    read(s, *, iostat=ios) v8
    if (ios <= 0) error stop 1

    s = '-129'
    read(s, *, iostat=ios) v8
    if (ios <= 0) error stop 2

    s = '32768'
    read(s, *, iostat=ios) v16
    if (ios <= 0) error stop 3

    s = '-32769'
    read(s, *, iostat=ios) v16
    if (ios <= 0) error stop 4

    s = '2147483648'
    read(s, *, iostat=ios) v32
    if (ios <= 0) error stop 5

    s = '-2147483649'
    read(s, *, iostat=ios) v32
    if (ios <= 0) error stop 6

    s = '9223372036854775808'
    read(s, *, iostat=ios) v64
    if (ios <= 0) error stop 7

    s = '-9223372036854775809'
    read(s, *, iostat=ios) v64
    if (ios <= 0) error stop 8

    s = '18446744073709551660'
    read(s, *, iostat=ios) v64
    if (ios <= 0) error stop 9

    ! --- List-directed internal reads: valid boundaries must succeed ---
    s = '127'
    read(s, *, iostat=ios) v8
    if (ios /= 0 .or. v8 /= huge(v8)) error stop 10

    s = '-128'
    read(s, *, iostat=ios) v8
    if (ios /= 0 .or. v8 /= -huge(v8) - 1_int8) error stop 11

    s = '32767'
    read(s, *, iostat=ios) v16
    if (ios /= 0 .or. v16 /= huge(v16)) error stop 12

    s = '-32768'
    read(s, *, iostat=ios) v16
    if (ios /= 0 .or. v16 /= -huge(v16) - 1_int16) error stop 13

    s = '2147483647'
    read(s, *, iostat=ios) v32
    if (ios /= 0 .or. v32 /= huge(v32)) error stop 14

    s = '-2147483648'
    read(s, *, iostat=ios) v32
    if (ios /= 0 .or. v32 /= -huge(v32) - 1_int32) error stop 15

    s = '9223372036854775807'
    read(s, *, iostat=ios) v64
    if (ios /= 0 .or. v64 /= huge(v64)) error stop 16

    s = '-9223372036854775808'
    read(s, *, iostat=ios) v64
    if (ios /= 0 .or. v64 /= -huge(v64) - 1_int64) error stop 17

    ! --- Formatted internal reads: overflow must give positive iostat ---
    s = '128'
    read(s, '(I30)', iostat=ios) v8
    if (ios <= 0) error stop 18

    s = '-129'
    read(s, '(I30)', iostat=ios) v8
    if (ios <= 0) error stop 19

    s = '32768'
    read(s, '(I30)', iostat=ios) v16
    if (ios <= 0) error stop 20

    s = '-32769'
    read(s, '(I30)', iostat=ios) v16
    if (ios <= 0) error stop 21

    s = '2147483648'
    read(s, '(I30)', iostat=ios) v32
    if (ios <= 0) error stop 22

    s = '-2147483649'
    read(s, '(I30)', iostat=ios) v32
    if (ios <= 0) error stop 23

    s = '9223372036854775808'
    read(s, '(I30)', iostat=ios) v64
    if (ios <= 0) error stop 24

    s = '-9223372036854775809'
    read(s, '(I30)', iostat=ios) v64
    if (ios <= 0) error stop 25

    s = '18446744073709551660'
    read(s, '(I30)', iostat=ios) v64
    if (ios <= 0) error stop 26

    ! --- Formatted internal reads: valid boundaries must succeed ---
    s = '127'
    read(s, '(I30)', iostat=ios) v8
    if (ios /= 0 .or. v8 /= huge(v8)) error stop 27

    s = '-128'
    read(s, '(I30)', iostat=ios) v8
    if (ios /= 0 .or. v8 /= -huge(v8) - 1_int8) error stop 28

    s = '32767'
    read(s, '(I30)', iostat=ios) v16
    if (ios /= 0 .or. v16 /= huge(v16)) error stop 29

    s = '-32768'
    read(s, '(I30)', iostat=ios) v16
    if (ios /= 0 .or. v16 /= -huge(v16) - 1_int16) error stop 30

    s = '2147483647'
    read(s, '(I30)', iostat=ios) v32
    if (ios /= 0 .or. v32 /= huge(v32)) error stop 31

    s = '-2147483648'
    read(s, '(I30)', iostat=ios) v32
    if (ios /= 0 .or. v32 /= -huge(v32) - 1_int32) error stop 32

    s = '9223372036854775807'
    read(s, '(I30)', iostat=ios) v64
    if (ios /= 0 .or. v64 /= huge(v64)) error stop 33

    s = '-9223372036854775808'
    read(s, '(I30)', iostat=ios) v64
    if (ios /= 0 .or. v64 /= -huge(v64) - 1_int64) error stop 34

    ! --- List-directed internal array reads ---
    s = '1 2147483648'
    read(s, *, iostat=ios) arr32
    if (ios <= 0) error stop 35

    s = '1 18446744073709551660'
    read(s, *, iostat=ios) arr64
    if (ios <= 0) error stop 36

    s = '-2147483648 2147483647'
    read(s, *, iostat=ios) arr32
    if (ios /= 0 .or. arr32(1) /= -huge(v32) - 1_int32 .or. arr32(2) /= huge(v32)) error stop 37

    s = '-9223372036854775808 9223372036854775807'
    read(s, *, iostat=ios) arr64
    if (ios /= 0 .or. arr64(1) /= -huge(v64) - 1_int64 .or. arr64(2) /= huge(v64)) error stop 38

    print *, "ok"
end program read_138
