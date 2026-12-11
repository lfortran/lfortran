module integer_kind_16_02_m
    implicit none
    integer(16), parameter :: mod_big_max = 170141183460469231731687303715884105727_16
    integer(16), parameter :: mod_big_min = -huge(0_16) - 1_16
    integer(16), parameter :: mod_ten20 = 100000000000000000000_16
    integer(16), parameter :: mod_pat = int(z'0123456789abcdef0123456789abcdef', 16)
    integer(16) :: mod_scalar
    integer(16) :: mod_arr(4)
end module integer_kind_16_02_m

program integer_kind_16_02
    use integer_kind_16_02_m
    implicit none

    integer(16) :: x, y, z, w, idx16
    integer(16) :: arr_out(4), arr_in(4)
    integer(16) :: nml_s, nml_a(3)
    character(len=256) :: buf
    character(len=256) :: nml_lines(16)
    integer :: u, ios
    namelist /i16_nml/ nml_s, nml_a

    ! 1. Module parameters and module variables (scalar & array)
    mod_scalar = mod_big_max - mod_ten20
    mod_arr = [mod_big_max, mod_big_min, mod_ten20, -mod_pat]
    if (mod_scalar /= 170141183460469231631687303715884105727_16) error stop 1
    if (mod_arr(1) /= huge(0_16)) error stop 2
    if (mod_arr(2) /= -huge(0_16) - 1_16) error stop 3
    if (mod_arr(3) /= 100000000000000000000_16) error stop 4
    if (mod_arr(4) /= -mod_pat) error stop 5

    ! 2. List-directed WRITE/READ: internal string (scalar & array, including huge and -huge-1)
    write(buf, *) mod_big_max, mod_big_min, 0_16, -mod_ten20
    x = 0_16; y = 0_16; z = 1_16; w = 0_16
    read(buf, *) x, y, z, w
    if (x /= mod_big_max) error stop 6
    if (y /= mod_big_min) error stop 7
    if (z /= 0_16) error stop 8
    if (w /= -mod_ten20) error stop 9

    arr_out = [mod_big_max, mod_big_min, mod_pat, -mod_ten20]
    write(buf, *) arr_out
    arr_in = 0_16
    read(buf, *) arr_in
    if (any(arr_in /= arr_out)) error stop 10

    ! 3. List-directed WRITE/READ: scratch file (scalar & array)
    open(newunit=u, status='scratch')
    write(u, *) mod_big_max, mod_big_min
    write(u, *) mod_arr
    rewind(u)
    x = 0_16; y = 0_16
    read(u, *) x, y
    arr_in = 0_16
    read(u, *) arr_in
    close(u)
    if (x /= mod_big_max .or. y /= mod_big_min) error stop 11
    if (any(arr_in /= mod_arr)) error stop 12

    ! 4. Formatted WRITE/READ with I (I0, Iw, Iw.m, SP, SS, width overflow ***)
    write(buf, '(I0)') mod_big_max
    if (trim(buf) /= '170141183460469231731687303715884105727') error stop 13
    write(buf, '(I0)') mod_big_min
    if (trim(buf) /= '-170141183460469231731687303715884105728') error stop 14

    write(buf, '(I42)') mod_big_max
    if (buf(1:42) /= '   170141183460469231731687303715884105727') error stop 15
    x = 0_16
    read(buf, '(I42)') x
    if (x /= mod_big_max) error stop 16

    write(buf, '(I40)') mod_big_min
    if (buf(1:40) /= '-170141183460469231731687303715884105728') error stop 17
    x = 0_16
    read(buf, '(I40)') x
    if (x /= mod_big_min) error stop 18

    write(buf, '(I25.24)') mod_ten20
    if (buf(1:25) /= ' 000100000000000000000000') error stop 19
    x = 0_16
    read(buf, '(I25)') x
    if (x /= mod_ten20) error stop 20

    write(buf, '(SP,I0,SS,1X,I0)') mod_ten20, mod_ten20
    if (trim(buf) /= '+100000000000000000000 100000000000000000000') error stop 21
    x = 0_16; y = 0_16
    read(buf, '(I22,1X,I21)') x, y
    if (x /= mod_ten20 .or. y /= mod_ten20) error stop 22

    write(buf, '(I10)') mod_ten20
    if (buf(1:10) /= '**********') error stop 23

    buf = 'XXXXXXXXXX'
    write(buf, '(I5.0)') 0_16
    if (buf(1:5) /= '     ') error stop 59
    buf = 'XXXXXXXXXX'
    write(buf, '(I0.0)') 0_16
    if (len_trim(buf) /= 0) error stop 60

    ! 5. Formatted WRITE/READ with B (B0, B128)
    write(buf, '(B0)') mod_big_max
    if (trim(buf) /= repeat('1', 127)) error stop 24
    write(buf, '(B128)') mod_big_max
    if (buf(1:128) /= ' ' // repeat('1', 127)) error stop 25
    x = 0_16
    read(buf, '(B128)') x
    if (x /= mod_big_max) error stop 26

    write(buf, '(B0)') mod_big_min
    if (trim(buf) /= '1' // repeat('0', 127)) error stop 27
    write(buf, '(B128)') mod_big_min
    if (buf(1:128) /= '1' // repeat('0', 127)) error stop 28
    x = 0_16
    read(buf, '(B128)') x
    if (x /= mod_big_min) error stop 29

    write(buf, '(B128)') -1_16
    if (buf(1:128) /= repeat('1', 128)) error stop 30
    x = 0_16
    read(buf, '(B128)') x
    if (x /= -1_16) error stop 31

    ! 6. Formatted WRITE/READ with O (O0, O43)
    write(buf, '(O0)') mod_big_max
    if (trim(buf) /= '1' // repeat('7', 42)) error stop 32
    write(buf, '(O43)') mod_big_max
    if (buf(1:43) /= '1' // repeat('7', 42)) error stop 33
    x = 0_16
    read(buf, '(O43)') x
    if (x /= mod_big_max) error stop 34

    write(buf, '(O0)') mod_big_min
    if (trim(buf) /= '2' // repeat('0', 42)) error stop 35
    write(buf, '(O43)') mod_big_min
    if (buf(1:43) /= '2' // repeat('0', 42)) error stop 36
    x = 0_16
    read(buf, '(O43)') x
    if (x /= mod_big_min) error stop 37

    write(buf, '(O43)') -1_16
    if (buf(1:43) /= '3' // repeat('7', 42)) error stop 38
    x = 0_16
    read(buf, '(O43)') x
    if (x /= -1_16) error stop 39

    ! 7. Formatted WRITE/READ with Z (Z0, Z32)
    write(buf, '(Z0)') mod_pat
    if (trim(buf) /= '123456789ABCDEF0123456789ABCDEF') error stop 40
    write(buf, '(Z32)') mod_pat
    if (buf(1:32) /= ' 123456789ABCDEF0123456789ABCDEF') error stop 41
    x = 0_16
    read(buf, '(Z32)') x
    if (x /= mod_pat) error stop 42

    write(buf, '(Z0)') mod_big_min
    if (trim(buf) /= '8' // repeat('0', 31)) error stop 43
    write(buf, '(Z32)') mod_big_min
    if (buf(1:32) /= '8' // repeat('0', 31)) error stop 44
    x = 0_16
    read(buf, '(Z32)') x
    if (x /= mod_big_min) error stop 45

    write(buf, '(Z32)') -1_16
    if (buf(1:32) /= repeat('F', 32)) error stop 46
    x = 0_16
    read(buf, '(Z32)') x
    if (x /= -1_16) error stop 47

    ! 8. Formatted WRITE with G (G0)
    write(buf, '(G0)') mod_big_max
    if (trim(buf) /= '170141183460469231731687303715884105727') error stop 48
    write(buf, '(G0)') mod_big_min
    if (trim(buf) /= '-170141183460469231731687303715884105728') error stop 49
    x = 0_16
    read(buf, '(I40)') x
    if (x /= mod_big_min) error stop 50

    ! 9. Unformatted WRITE/READ (scratch file, scalar & array)
    open(newunit=u, form='unformatted', status='scratch')
    write(u) mod_scalar
    write(u) mod_arr
    rewind(u)
    x = 0_16
    arr_in = 0_16
    read(u) x
    read(u) arr_in
    close(u)
    if (x /= mod_scalar) error stop 51
    if (any(arr_in /= mod_arr)) error stop 52

    ! 10. Namelist WRITE/READ: scratch file (scalar & array, >64-bit & negative)
    nml_s = mod_big_min
    nml_a = [mod_big_max, -mod_ten20, mod_pat]
    open(newunit=u, status='scratch')
    write(u, nml=i16_nml)
    rewind(u)
    nml_s = 0_16
    nml_a = 0_16
    read(u, nml=i16_nml, iostat=ios)
    close(u)
    if (ios /= 0) error stop 53
    if (nml_s /= mod_big_min) error stop 54
    if (nml_a(1) /= mod_big_max .or. nml_a(2) /= -mod_ten20 .or. nml_a(3) /= mod_pat) error stop 55

    ! 11. Namelist WRITE/READ: internal character array (scalar & array, >64-bit & negative)
    nml_s = mod_big_max
    nml_a = [mod_big_min, mod_ten20, -mod_pat]
    nml_lines = ''
    write(nml_lines, nml=i16_nml)
    nml_s = 0_16
    nml_a = 0_16
    read(nml_lines, nml=i16_nml, iostat=ios)
    if (ios /= 0) error stop 56
    if (nml_s /= mod_big_max) error stop 57
    if (nml_a(1) /= mod_big_min .or. nml_a(2) /= mod_ten20 .or. nml_a(3) /= -mod_pat) error stop 58

    ! 12. Implied-DO READ with integer(16) loop variable
    buf = '100000000000000000000 -170141183460469231731687303715884105728 42'
    arr_in = 0_16
    idx16 = 0_16
    read(buf, *) (arr_in(idx16), idx16 = 1_16, 3_16)
    if (arr_in(1) /= mod_ten20 .or. arr_in(2) /= mod_big_min .or. arr_in(3) /= 42_16) error stop 61
    if (idx16 /= 4_16) error stop 62

    print *, "ok"
end program integer_kind_16_02
