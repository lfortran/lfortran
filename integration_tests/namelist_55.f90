! Namelist I/O of derived types must process components in Fortran
! declaration order (parent components first, then child components,
! F2018 13.11.3.1 / 13.11.4.1), not alphabetical order.
program namelist_55
    implicit none

    ! 1. Mixed types in non-alphabetical order (NEMO fld_n pattern)
    type :: fld_n
        character(len=256) :: clname = ''
        real(8)            :: freqh = 0.0d0
        character(len=34)  :: clvar = ''
        logical            :: ln_tint = .false.
        logical            :: ln_clim = .false.
        character(len=8)   :: clftyp = ''
    end type

    ! 2. Reproducer from #16685
    type :: pair_t
        real    :: r = 0.0
        integer :: k = 0
    end type

    ! 3. Nested derived type + array component in non-alphabetical order
    type :: inner_t
        real    :: w = 0.0
        integer :: a = 0
    end type
    type :: outer_t
        integer          :: z(2) = 0
        type(inner_t)    :: m
        character(len=6) :: b = ''
    end type

    ! 4. Multi-level extended derived type (grandparent -> parent -> child)
    type :: gp_t
        integer :: z_gp = 0
        real    :: m_gp = 0.0
    end type
    type, extends(gp_t) :: par_t
        character(len=8) :: y_par = ''
        logical          :: b_par = .false.
    end type
    type, extends(par_t) :: child_t
        integer :: a_ch = 0
        real    :: x_ch = 0.0
    end type

    ! 5. Array of derived types with non-alphabetical components
    type :: arr_item_t
        integer :: z_val = 0
        integer :: a_val = 0
    end type

    type(fld_n)      :: sn
    type(pair_t)     :: z
    type(outer_t)    :: o
    type(child_t)    :: ch
    type(arr_item_t) :: items(2)

    namelist /nam_nemo/ sn
    namelist /nam_pair/ z
    namelist /nam_nest/ o
    namelist /nam_ext/  ch
    namelist /nam_arr/  items

    character(len=512) :: buf(30)
    integer :: u, ios
    integer :: p1, p2, p3, p4, p5, p6

    ! --- Test 1: Positional whole-object READ of mixed-type struct ---
    buf = ''
    buf(1) = "&nam_nemo"
    buf(2) = "  sn = 'NOT USED', -12.0, 'power_bot', .false., .true., 'yearly'"
    buf(3) = "/"
    read(buf, nml=nam_nemo, iostat=ios)
    if (ios /= 0) error stop 101
    if (trim(sn%clname) /= 'NOT USED') error stop 102
    if (abs(sn%freqh - (-12.0d0)) > 1.0d-12) error stop 103
    if (trim(sn%clvar) /= 'power_bot') error stop 104
    if (sn%ln_tint .neqv. .false.) error stop 105
    if (sn%ln_clim .neqv. .true.) error stop 106
    if (trim(sn%clftyp) /= 'yearly') error stop 107

    ! Test 1b: WRITE declaration order and round-trip READ back
    open(newunit=u, status='scratch', delim='apostrophe')
    write(u, nml=nam_nemo)
    rewind(u)
    call read_lines(u, buf)
    p1 = find_pos(buf, 'CLNAME')
    p2 = find_pos(buf, 'FREQH')
    p3 = find_pos(buf, 'CLVAR')
    p4 = find_pos(buf, 'LN_TINT')
    p5 = find_pos(buf, 'LN_CLIM')
    p6 = find_pos(buf, 'CLFTYP')
    if (.not. (p1 > 0 .and. p2 > p1 .and. p3 > p2 .and. p4 > p3 .and. &
               p5 > p4 .and. p6 > p5)) error stop 108

    sn = fld_n('', 0.0d0, '', .true., .false., '')
    rewind(u)
    read(u, nml=nam_nemo, iostat=ios)
    close(u)
    if (ios /= 0) error stop 109
    if (trim(sn%clname) /= 'NOT USED') error stop 110
    if (abs(sn%freqh - (-12.0d0)) > 1.0d-12) error stop 111
    if (trim(sn%clvar) /= 'power_bot') error stop 112
    if (sn%ln_tint .neqv. .false.) error stop 113
    if (sn%ln_clim .neqv. .true.) error stop 114
    if (trim(sn%clftyp) /= 'yearly') error stop 115

    ! Test 1c: Component-qualified READ in arbitrary order
    buf = ''
    buf(1) = "&nam_nemo"
    buf(2) = "  sn%clftyp = 'daily', sn%freqh = 6.0, sn%clname = 'wind'"
    buf(3) = "/"
    read(buf, nml=nam_nemo, iostat=ios)
    if (ios /= 0) error stop 116
    if (trim(sn%clftyp) /= 'daily') error stop 117
    if (abs(sn%freqh - 6.0d0) > 1.0d-12) error stop 118
    if (trim(sn%clname) /= 'wind') error stop 119
    if (trim(sn%clvar) /= 'power_bot') error stop 120

    ! --- Test 2: Reproducer from #16685 ---
    buf = ''
    buf(1) = "&nam_pair"
    buf(2) = "  z = 3.5, 19"
    buf(3) = "/"
    read(buf, nml=nam_pair, iostat=ios)
    if (ios /= 0) error stop 201
    if (abs(z%r - 3.5) > 1.0e-6) error stop 202
    if (z%k /= 19) error stop 203

    buf = ''
    write(buf, nml=nam_pair)
    p1 = find_pos(buf, 'Z%R')
    p2 = find_pos(buf, 'Z%K')
    if (.not. (p1 > 0 .and. p2 > p1)) error stop 204

    ! --- Test 3: Nested derived type + array component ---
    buf = ''
    buf(1) = "&nam_nest"
    buf(2) = "  o = 10, 20, 4.25, 7, 'hello'"
    buf(3) = "/"
    read(buf, nml=nam_nest, iostat=ios)
    if (ios /= 0) error stop 301
    if (any(o%z /= [10, 20])) error stop 302
    if (abs(o%m%w - 4.25) > 1.0e-6) error stop 303
    if (o%m%a /= 7) error stop 304
    if (trim(o%b) /= 'hello') error stop 305

    ! Sub-object positional READ
    buf = ''
    buf(1) = "&nam_nest"
    buf(2) = "  o%m = 9.5, 12"
    buf(3) = "/"
    read(buf, nml=nam_nest, iostat=ios)
    if (ios /= 0) error stop 306
    if (abs(o%m%w - 9.5) > 1.0e-6) error stop 307
    if (o%m%a /= 12) error stop 308
    if (any(o%z /= [10, 20])) error stop 309
    if (trim(o%b) /= 'hello') error stop 310

    ! WRITE declaration order and round-trip READ back
    open(newunit=u, status='scratch', delim='apostrophe')
    write(u, nml=nam_nest)
    rewind(u)
    call read_lines(u, buf)
    p1 = find_pos(buf, 'O%Z')
    p2 = find_pos(buf, 'O%M%W')
    p3 = find_pos(buf, 'O%M%A')
    p4 = find_pos(buf, 'O%B')
    if (.not. (p1 > 0 .and. p2 > p1 .and. p3 > p2 .and. p4 > p3)) error stop 311

    o%z = 0; o%m%w = 0.0; o%m%a = 0; o%b = ''
    rewind(u)
    read(u, nml=nam_nest, iostat=ios)
    close(u)
    if (ios /= 0) error stop 312
    if (any(o%z /= [10, 20])) error stop 313
    if (abs(o%m%w - 9.5) > 1.0e-6) error stop 314
    if (o%m%a /= 12) error stop 315
    if (trim(o%b) /= 'hello') error stop 316

    ! --- Test 4: Multi-level extended derived type WRITE order & round-trip ---
    ch%z_gp = 11
    ch%m_gp = 2.5
    ch%y_par = 'parent'
    ch%b_par = .true.
    ch%a_ch = 33
    ch%x_ch = 4.75
    open(newunit=u, status='scratch', delim='apostrophe')
    write(u, nml=nam_ext)
    rewind(u)
    call read_lines(u, buf)
    p1 = find_pos(buf, 'Z_GP')
    p2 = find_pos(buf, 'M_GP')
    p3 = find_pos(buf, 'Y_PAR')
    p4 = find_pos(buf, 'B_PAR')
    p5 = find_pos(buf, 'A_CH')
    p6 = find_pos(buf, 'X_CH')
    if (.not. (p1 > 0 .and. p2 > p1 .and. p3 > p2 .and. p4 > p3 .and. &
               p5 > p4 .and. p6 > p5)) error stop 401

    ch%z_gp = 0; ch%m_gp = 0.0; ch%y_par = ''; ch%b_par = .false.
    ch%a_ch = 0; ch%x_ch = 0.0
    rewind(u)
    read(u, nml=nam_ext, iostat=ios)
    close(u)
    if (ios /= 0) error stop 402
    if (ch%z_gp /= 11) error stop 403
    if (abs(ch%m_gp - 2.5) > 1.0e-6) error stop 404
    if (trim(ch%y_par) /= 'parent') error stop 405
    if (ch%b_par .neqv. .true.) error stop 406
    if (ch%a_ch /= 33) error stop 407
    if (abs(ch%x_ch - 4.75) > 1.0e-6) error stop 408

    ! --- Test 5: Array of derived types WRITE order & round-trip ---
    items(1) = arr_item_t(100, 1)
    items(2) = arr_item_t(200, 2)
    buf = ''
    write(buf, nml=nam_arr)
    p1 = find_pos(buf, 'Z_VAL')
    p2 = find_pos(buf, 'A_VAL')
    if (.not. (p1 > 0 .and. p2 > p1)) error stop 501

    items%z_val = 0
    items%a_val = 0
    read(buf, nml=nam_arr, iostat=ios)
    if (ios /= 0) error stop 502
    if (any(items%z_val /= [100, 200])) error stop 503
    if (any(items%a_val /= [1, 2])) error stop 504

    print *, "ok"

contains

    subroutine read_lines(unit_num, lines)
        integer, intent(in) :: unit_num
        character(len=*), intent(out) :: lines(:)
        integer :: i, st
        lines = ''
        do i = 1, size(lines)
            read(unit_num, '(A)', iostat=st) lines(i)
            if (st /= 0) exit
        end do
    end subroutine

    integer function find_pos(lines, key)
        character(len=*), intent(in) :: lines(:), key
        integer :: i, idx
        find_pos = 0
        do i = 1, size(lines)
            idx = index(lines(i), key)
            if (idx > 0) then
                find_pos = (i - 1) * len(lines(1)) + idx
                return
            end if
        end do
    end function

end program namelist_55
