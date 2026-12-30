program namelist_61
    implicit none

    type :: item_t
        character(len=8) :: names(2)
        character(len=4) :: mat(2, 2)
        integer :: id
    end type

    type :: lb_t
        character(len=6) :: codes(-1:0)
        integer :: val
    end type

    type :: inner_t
        character(len=6) :: tags(2)
    end type

    type :: outer_t
        type(inner_t) :: inner(2)
    end type

    call test_1d_and_2d_roundtrip()
    call test_subscripts_and_lbounds()
    call test_whole_array_and_repeat()
    call test_nested_dt_arrays()
    call test_allocatable_and_strided_dt_array()

contains

    subroutine test_1d_and_2d_roundtrip()
        type(item_t) :: arr(2)
        namelist /nl1/ arr
        character(len=256) :: buf(20)

        arr(1)%names = ['alpha 1 ', 'beta 2  ']
        arr(1)%mat(1, 1) = 'a11 '
        arr(1)%mat(2, 1) = 'a21 '
        arr(1)%mat(1, 2) = 'a12 '
        arr(1)%mat(2, 2) = 'a22 '
        arr(1)%id = 10

        arr(2)%names = ['gamma 3 ', 'delta 4 ']
        arr(2)%mat(1, 1) = 'b11 '
        arr(2)%mat(2, 1) = 'b21 '
        arr(2)%mat(1, 2) = 'b12 '
        arr(2)%mat(2, 2) = 'b22 '
        arr(2)%id = 20

        buf = ''
        write(buf, nml=nl1, delim='quote')

        arr(1)%names = '        '
        arr(1)%mat = '    '
        arr(1)%id = 0
        arr(2)%names = '        '
        arr(2)%mat = '    '
        arr(2)%id = 0

        read(buf, nml=nl1)
        if (arr(1)%names(1) /= 'alpha 1 ') error stop 1
        if (arr(1)%names(2) /= 'beta 2  ') error stop 2
        if (arr(1)%mat(1, 1) /= 'a11 ') error stop 3
        if (arr(1)%mat(2, 1) /= 'a21 ') error stop 4
        if (arr(1)%mat(1, 2) /= 'a12 ') error stop 5
        if (arr(1)%mat(2, 2) /= 'a22 ') error stop 6
        if (arr(1)%id /= 10) error stop 7
        if (arr(2)%names(1) /= 'gamma 3 ') error stop 8
        if (arr(2)%names(2) /= 'delta 4 ') error stop 9
        if (arr(2)%mat(1, 1) /= 'b11 ') error stop 10
        if (arr(2)%mat(2, 1) /= 'b21 ') error stop 11
        if (arr(2)%mat(1, 2) /= 'b12 ') error stop 12
        if (arr(2)%mat(2, 2) /= 'b22 ') error stop 13
        if (arr(2)%id /= 20) error stop 14
    end subroutine

    subroutine test_subscripts_and_lbounds()
        type(lb_t) :: lb_arr(0:1)
        namelist /nl2/ lb_arr
        character(len=256) :: buf(10)

        lb_arr(0)%codes(-1) = 'init0a'
        lb_arr(0)%codes(0)  = 'init0b'
        lb_arr(0)%val = 1
        lb_arr(1)%codes(-1) = 'init1a'
        lb_arr(1)%codes(0)  = 'init1b'
        lb_arr(1)%val = 2

        buf = ''
        buf(1) = "&nl2 lb_arr(0)%codes(0) = 'new0b', lb_arr(1)%codes(-1) = 'new1a' /"
        read(buf, nml=nl2)
        if (lb_arr(0)%codes(-1) /= 'init0a') error stop 21
        if (lb_arr(0)%codes(0)  /= 'new0b ') error stop 22
        if (lb_arr(1)%codes(-1) /= 'new1a ') error stop 23
        if (lb_arr(1)%codes(0)  /= 'init1b') error stop 24

        buf = ''
        write(buf, nml=nl2, delim='apostrophe')
        lb_arr(0)%codes = '      '
        lb_arr(1)%codes = '      '
        lb_arr(0)%val = 0
        lb_arr(1)%val = 0
        read(buf, nml=nl2)
        if (lb_arr(0)%codes(-1) /= 'init0a') error stop 25
        if (lb_arr(0)%codes(0)  /= 'new0b ') error stop 26
        if (lb_arr(1)%codes(-1) /= 'new1a ') error stop 27
        if (lb_arr(1)%codes(0)  /= 'init1b') error stop 28
        if (lb_arr(0)%val /= 1) error stop 29
        if (lb_arr(1)%val /= 2) error stop 30
    end subroutine

    subroutine test_whole_array_and_repeat()
        type(item_t) :: arr(2)
        namelist /nl3/ arr
        character(len=256) :: buf(10)

        arr(1)%names = ['keep1   ', 'keep2   ']
        arr(1)%mat = 'keep'
        arr(1)%id = 1
        arr(2)%names = ['keep3   ', 'keep4   ']
        arr(2)%mat = 'keep'
        arr(2)%id = 2

        buf = ''
        buf(1) = "&nl3 arr(1)%names = 2*'rep', arr(2)%names = , 'only2' /"
        read(buf, nml=nl3)
        if (arr(1)%names(1) /= 'rep     ') error stop 31
        if (arr(1)%names(2) /= 'rep     ') error stop 32
        if (arr(2)%names(1) /= 'keep3   ') error stop 33
        if (arr(2)%names(2) /= 'only2   ') error stop 34

        buf = ''
        buf(1) = "&nl3 arr = 'n1', 'n2', 'm1', 'm2', 'm3', 'm4', 100,"
        buf(2) = "           'n3', 'n4', 'm5', 'm6', 'm7', 'm8', 200 /"
        read(buf, nml=nl3)
        if (arr(1)%names(1) /= 'n1      ') error stop 35
        if (arr(1)%names(2) /= 'n2      ') error stop 36
        if (arr(1)%mat(1, 1) /= 'm1  ') error stop 37
        if (arr(1)%mat(2, 1) /= 'm2  ') error stop 38
        if (arr(1)%mat(1, 2) /= 'm3  ') error stop 39
        if (arr(1)%mat(2, 2) /= 'm4  ') error stop 40
        if (arr(1)%id /= 100) error stop 41
        if (arr(2)%names(1) /= 'n3      ') error stop 42
        if (arr(2)%names(2) /= 'n4      ') error stop 43
        if (arr(2)%mat(1, 1) /= 'm5  ') error stop 44
        if (arr(2)%mat(2, 1) /= 'm6  ') error stop 45
        if (arr(2)%mat(1, 2) /= 'm7  ') error stop 46
        if (arr(2)%mat(2, 2) /= 'm8  ') error stop 47
        if (arr(2)%id /= 200) error stop 48
    end subroutine

    subroutine test_nested_dt_arrays()
        type(outer_t) :: o(2)
        namelist /nl4/ o
        character(len=256) :: buf(20)

        o(1)%inner(1)%tags = ['o1i1t1', 'o1i1t2']
        o(1)%inner(2)%tags = ['o1i2t1', 'o1i2t2']
        o(2)%inner(1)%tags = ['o2i1t1', 'o2i1t2']
        o(2)%inner(2)%tags = ['o2i2t1', 'o2i2t2']

        buf = ''
        write(buf, nml=nl4, delim='quote')

        o(1)%inner(1)%tags = ''
        o(1)%inner(2)%tags = ''
        o(2)%inner(1)%tags = ''
        o(2)%inner(2)%tags = ''

        read(buf, nml=nl4)
        if (o(1)%inner(1)%tags(1) /= 'o1i1t1') error stop 51
        if (o(1)%inner(1)%tags(2) /= 'o1i1t2') error stop 52
        if (o(1)%inner(2)%tags(1) /= 'o1i2t1') error stop 53
        if (o(1)%inner(2)%tags(2) /= 'o1i2t2') error stop 54
        if (o(2)%inner(1)%tags(1) /= 'o2i1t1') error stop 55
        if (o(2)%inner(1)%tags(2) /= 'o2i1t2') error stop 56
        if (o(2)%inner(2)%tags(1) /= 'o2i2t1') error stop 57
        if (o(2)%inner(2)%tags(2) /= 'o2i2t2') error stop 58
    end subroutine

    subroutine test_allocatable_and_strided_dt_array()
        type(inner_t), allocatable :: a(:)
        namelist /nl5_alloc/ a
        character(len=256) :: buf(20)

        allocate(a(4))
        a(1)%tags = ['a1t1  ', 'a1t2  ']
        a(2)%tags = ['a2t1  ', 'a2t2  ']
        a(3)%tags = ['a3t1  ', 'a3t2  ']
        a(4)%tags = ['a4t1  ', 'a4t2  ']

        buf = ''
        write(buf, nml=nl5_alloc, delim='quote')
        a(1)%tags = ''
        a(2)%tags = ''
        a(3)%tags = ''
        a(4)%tags = ''
        read(buf, nml=nl5_alloc)
        if (a(1)%tags(1) /= 'a1t1  ') error stop 59
        if (a(3)%tags(2) /= 'a3t2  ') error stop 60

        call check_assumed_shape(a(1:4:2))
        if (a(1)%tags(1) /= 's1t1  ') error stop 61
        if (a(1)%tags(2) /= 's1t2  ') error stop 62
        if (a(2)%tags(1) /= 'a2t1  ') error stop 63
        if (a(2)%tags(2) /= 'a2t2  ') error stop 64
        if (a(3)%tags(1) /= 's2t1  ') error stop 65
        if (a(3)%tags(2) /= 's2t2  ') error stop 66
        if (a(4)%tags(1) /= 'a4t1  ') error stop 67
        if (a(4)%tags(2) /= 'a4t2  ') error stop 68
    end subroutine

    subroutine check_assumed_shape(x)
        type(inner_t), intent(inout) :: x(:)
        namelist /nl5/ x
        character(len=256) :: buf(10)

        buf = ''
        buf(1) = "&nl5 x(1)%tags = 's1t1', 's1t2', x(2)%tags = 's2t1', 's2t2' /"
        read(buf, nml=nl5)
    end subroutine

end program
