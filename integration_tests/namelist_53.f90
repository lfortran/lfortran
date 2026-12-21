! Namelist READ and WRITE of derived-type arrays:
! - subscripted elements and array sections in element-major order
! - whole-array READ in element-major order
! - indexed component designators arr(i)%comp and arr(i:j)%comp
! - character components inside derived-type arrays (READ and WRITE round-trip)
! - non-1 lower bounds, 2D arrays, allocatable arrays, and array components
! - out-of-bounds and invalid subscript diagnostics with iostat=
! - scalar derived types with array components (component-major order preserved)
program namelist_53
    implicit none

    ! Component names are in alphabetical order (a, b, c, d) so this test is
    ! independent of declaration-order vs alphabetical-order struct emission.
    type :: tracer_t
        character(len=16) :: a = ''
        character(len=32) :: b = ''
        integer :: c = 0
        logical :: d = .false.
    end type

    type :: pair_t
        integer :: a = 0
        real :: b = 0.0
    end type

    type :: with_arr_t
        integer :: a(2) = 0
        real :: b = 0.0
    end type

    type :: scalar_arrs_t
        integer :: a(3) = 0
        real :: b(3) = 0.0
    end type

    type :: inner_t
        integer :: a = 0
        character(len=8) :: b = ''
    end type

    type :: outer_t
        type(inner_t) :: in(2)
        integer :: z = 0
    end type

    type(tracer_t) :: tr(4)
    type(pair_t) :: p(3)
    type(pair_t) :: p_lb(0:2)
    type(pair_t) :: p2d(2, 2)
    type(pair_t), allocatable :: pa(:)
    type(with_arr_t) :: wa(2)
    type(scalar_arrs_t) :: s
    type(outer_t) :: o(2)
    character(len=200) :: buf(12)
    integer :: ios, u

    namelist /nml_tr/ tr
    namelist /nml_p/ p
    namelist /nml_lb/ p_lb
    namelist /nml_2d/ p2d
    namelist /nml_pa/ pa
    namelist /nml_wa/ wa
    namelist /nml_s/ s
    namelist /nml_o/ o

    ! 1. Subscripted element assignments (full, partial, non-sequential, indexed component)
    tr = tracer_t('init', 'initial', -1, .false.)
    buf = ''
    buf(1) = "&nml_tr"
    buf(2) = "  tr(3) = 'NO3', 'Nitrate', 30, .true."
    buf(3) = "  tr(1) = 'DIC', 'Dissolved Inorganic Carbon'"
    buf(4) = "  tr(4)%a = 'O2', tr(4)%c = 40"
    buf(5) = "/"
    read(buf, nml=nml_tr, iostat=ios)
    if (ios /= 0) error stop 1
    if (trim(tr(1)%a) /= 'DIC' .or. trim(tr(1)%b) /= 'Dissolved Inorganic Carbon') error stop 2
    if (tr(1)%c /= -1 .or. tr(1)%d .neqv. .false.) error stop 3
    if (trim(tr(2)%a) /= 'init' .or. trim(tr(2)%b) /= 'initial' .or. tr(2)%c /= -1) error stop 4
    if (trim(tr(3)%a) /= 'NO3' .or. trim(tr(3)%b) /= 'Nitrate' .or. tr(3)%c /= 30 .or. (.not. tr(3)%d)) error stop 5
    if (trim(tr(4)%a) /= 'O2' .or. trim(tr(4)%b) /= 'initial' .or. tr(4)%c /= 40) error stop 6

    ! 2. Array section of derived type (element-major order)
    tr = tracer_t('init', 'initial', -1, .false.)
    buf = ''
    buf(1) = "&nml_tr"
    buf(2) = "  tr(2:3) = 'A2', 'Desc2', 20, .true., 'A3', 'Desc3', 30, .false."
    buf(3) = "/"
    read(buf, nml=nml_tr, iostat=ios)
    if (ios /= 0) error stop 7
    if (trim(tr(1)%a) /= 'init') error stop 8
    if (trim(tr(2)%a) /= 'A2' .or. trim(tr(2)%b) /= 'Desc2' .or. tr(2)%c /= 20 .or. (.not. tr(2)%d)) error stop 9
    if (trim(tr(3)%a) /= 'A3' .or. trim(tr(3)%b) /= 'Desc3' .or. tr(3)%c /= 30 .or. tr(3)%d) error stop 10
    if (trim(tr(4)%a) /= 'init') error stop 11

    ! 3. Whole array of derived type (element-major order) and strided section
    p = pair_t(-1, -1.0)
    buf = ''
    buf(1) = "&nml_p"
    buf(2) = "  p = 1, 1.5, 2, 2.5, 3, 3.5"
    buf(3) = "/"
    read(buf, nml=nml_p, iostat=ios)
    if (ios /= 0) error stop 12
    if (any(p%a /= [1, 2, 3])) error stop 13
    if (any(abs(p%b - [1.5, 2.5, 3.5]) > 1e-6)) error stop 14

    p = pair_t(-1, -1.0)
    buf = ''
    buf(1) = "&nml_p"
    buf(2) = "  p(1:3:2) = 10, 1.25, 30, 3.25"
    buf(3) = "/"
    read(buf, nml=nml_p, iostat=ios)
    if (ios /= 0) error stop 15
    if (any(p%a /= [10, -1, 30])) error stop 16
    if (any(abs(p%b - [1.25, -1.0, 3.25]) > 1e-6)) error stop 17

    ! 4. Indexed component and component sections
    p = pair_t(0, 0.0)
    buf = ''
    buf(1) = "&nml_p"
    buf(2) = "  p(2:3)%a = 20, 30"
    buf(3) = "  p(2)%b = 4.5"
    buf(4) = "/"
    read(buf, nml=nml_p, iostat=ios)
    if (ios /= 0) error stop 18
    if (any(p%a /= [0, 20, 30])) error stop 19
    if (any(abs(p%b - [0.0, 4.5, 0.0]) > 1e-6)) error stop 20

    ! 5. Non-1 lower bounds (fixed-size and allocatable)
    p_lb = pair_t(-1, -1.0)
    buf = ''
    buf(1) = "&nml_lb"
    buf(2) = "  p_lb(0) = 10, 1.5"
    buf(3) = "  p_lb(2)%a = 30"
    buf(4) = "/"
    read(buf, nml=nml_lb, iostat=ios)
    if (ios /= 0) error stop 21
    if (p_lb(0)%a /= 10 .or. abs(p_lb(0)%b - 1.5) > 1e-6) error stop 22
    if (p_lb(1)%a /= -1 .or. abs(p_lb(1)%b + 1.0) > 1e-6) error stop 23
    if (p_lb(2)%a /= 30 .or. abs(p_lb(2)%b + 1.0) > 1e-6) error stop 24

    allocate(pa(-1:1))
    pa = pair_t(-1, -1.0)
    buf = ''
    buf(1) = "&nml_pa"
    buf(2) = "  pa(-1:0) = 11, 1.1, 22, 2.2"
    buf(3) = "  pa(1)%b = 3.3"
    buf(4) = "/"
    read(buf, nml=nml_pa, iostat=ios)
    if (ios /= 0) error stop 25
    if (pa(-1)%a /= 11 .or. abs(pa(-1)%b - 1.1) > 1e-5) error stop 26
    if (pa(0)%a /= 22 .or. abs(pa(0)%b - 2.2) > 1e-5) error stop 27
    if (pa(1)%a /= -1 .or. abs(pa(1)%b - 3.3) > 1e-5) error stop 28

    ! 6. 2D derived-type array (element, section, indexed component)
    p2d = pair_t(0, 0.0)
    buf = ''
    buf(1) = "&nml_2d"
    buf(2) = "  p2d(2, 1) = 21, 2.1"
    buf(3) = "  p2d(:, 2) = 12, 1.2, 22, 2.2"
    buf(4) = "  p2d(1, 1)%b = 1.1"
    buf(5) = "/"
    read(buf, nml=nml_2d, iostat=ios)
    if (ios /= 0) error stop 29
    if (p2d(1, 1)%a /= 0 .or. abs(p2d(1, 1)%b - 1.1) > 1e-5) error stop 30
    if (p2d(2, 1)%a /= 21 .or. abs(p2d(2, 1)%b - 2.1) > 1e-5) error stop 31
    if (p2d(1, 2)%a /= 12 .or. abs(p2d(1, 2)%b - 1.2) > 1e-5) error stop 32
    if (p2d(2, 2)%a /= 22 .or. abs(p2d(2, 2)%b - 2.2) > 1e-5) error stop 33

    ! 7. Derived-type array with an array component
    wa(1) = with_arr_t([0, 0], 0.0)
    wa(2) = with_arr_t([0, 0], 0.0)
    buf = ''
    buf(1) = "&nml_wa"
    buf(2) = "  wa(2) = 10, 20, 3.5"
    buf(3) = "  wa(1)%a = 1, 2"
    buf(4) = "  wa(2)%a(2) = 99"
    buf(5) = "/"
    read(buf, nml=nml_wa, iostat=ios)
    if (ios /= 0) error stop 34
    if (any(wa(1)%a /= [1, 2]) .or. abs(wa(1)%b) > 1e-6) error stop 35
    if (any(wa(2)%a /= [10, 99]) .or. abs(wa(2)%b - 3.5) > 1e-6) error stop 36

    wa(1) = with_arr_t([0, 0], 0.0)
    wa(2) = with_arr_t([0, 0], 0.0)
    buf = ''
    buf(1) = "&nml_wa"
    buf(2) = "  wa = 1, 2, 1.5, 3, 4, 2.5"
    buf(3) = "/"
    read(buf, nml=nml_wa, iostat=ios)
    if (ios /= 0) error stop 37
    if (any(wa(1)%a /= [1, 2]) .or. abs(wa(1)%b - 1.5) > 1e-6) error stop 38
    if (any(wa(2)%a /= [3, 4]) .or. abs(wa(2)%b - 2.5) > 1e-6) error stop 39

    ! 8. Out-of-bounds and invalid subscripts with iostat=
    buf = ''
    buf(1) = "&nml_p"
    buf(2) = "  p(4) = 9, 9.0"
    buf(3) = "/"
    read(buf, nml=nml_p, iostat=ios)
    if (ios == 0) error stop 40

    buf = ''
    buf(1) = "&nml_p"
    buf(2) = "  p(0)%a = 9"
    buf(3) = "/"
    read(buf, nml=nml_p, iostat=ios)
    if (ios == 0) error stop 41

    buf = ''
    buf(1) = "&nml_lb"
    buf(2) = "  p_lb(-1) = 9, 9.0"
    buf(3) = "/"
    read(buf, nml=nml_lb, iostat=ios)
    if (ios == 0) error stop 42

    buf = ''
    buf(1) = "&nml_s"
    buf(2) = "  s(1) = 1"
    buf(3) = "/"
    read(buf, nml=nml_s, iostat=ios)
    if (ios == 0) error stop 43

    ! 9. Scalar derived type with same-shaped array components (component-major!)
    s = scalar_arrs_t([0, 0, 0], [0.0, 0.0, 0.0])
    buf = ''
    buf(1) = "&nml_s"
    buf(2) = "  s = 1, 2, 3, 4.5, 5.5, 6.5"
    buf(3) = "/"
    read(buf, nml=nml_s, iostat=ios)
    if (ios /= 0) error stop 44
    if (any(s%a /= [1, 2, 3])) error stop 45
    if (any(abs(s%b - [4.5, 5.5, 6.5]) > 1e-6)) error stop 46

    ! 10. Repeat counts on derived-type array component and bounds check
    wa(1) = with_arr_t([0, 0], 0.0)
    wa(2) = with_arr_t([0, 0], 0.0)
    buf = ''
    buf(1) = "&nml_wa"
    buf(2) = "  wa(1)%a = 2*7"
    buf(3) = "/"
    read(buf, nml=nml_wa, iostat=ios)
    if (ios /= 0) error stop 47
    if (any(wa(1)%a /= [7, 7])) error stop 48

    buf = ''
    buf(1) = "&nml_p"
    buf(2) = "  p(1) = 5*1"
    buf(3) = "/"
    read(buf, nml=nml_p, iostat=ios)
    if (ios == 0) error stop 49

    ! 11. Namelist WRITE + READ round-trip of derived-type array with CHARACTER
    tr(1) = tracer_t('DIC', 'Dissolved C', 1, .true.)
    tr(2) = tracer_t('ALK', 'Alkalinity', 2, .false.)
    tr(3) = tracer_t('O2', 'Oxygen', 3, .true.)
    tr(4) = tracer_t('PO4', 'Phosphate', 4, .false.)
    open(newunit=u, status='scratch', delim='apostrophe')
    write(u, nml=nml_tr)
    rewind(u)
    tr = tracer_t('', '', 0, .false.)
    read(u, nml=nml_tr, iostat=ios)
    close(u)
    if (ios /= 0) error stop 50
    if (trim(tr(1)%a) /= 'DIC' .or. trim(tr(1)%b) /= 'Dissolved C' .or. tr(1)%c /= 1 .or. (.not. tr(1)%d)) error stop 51
    if (trim(tr(2)%a) /= 'ALK' .or. trim(tr(2)%b) /= 'Alkalinity' .or. tr(2)%c /= 2 .or. tr(2)%d) error stop 52
    if (trim(tr(3)%a) /= 'O2' .or. trim(tr(3)%b) /= 'Oxygen' .or. tr(3)%c /= 3 .or. (.not. tr(3)%d)) error stop 53
    if (trim(tr(4)%a) /= 'PO4' .or. trim(tr(4)%b) /= 'Phosphate' .or. tr(4)%c /= 4 .or. tr(4)%d) error stop 54

    ! 12. Nested derived-type arrays with character components and multi-level subscripts
    buf = ''
    buf(1) = "&nml_o"
    buf(2) = "  o = 1, 'aa', 2, 'bb', 10, 3, 'cc', 4, 'dd', 20"
    buf(3) = "  o(1)%in(2)%a"
    buf(4) = "  = 99"
    buf(5) = "  o(2)%in(1)%b = 'zz'"
    buf(6) = "/"
    read(buf, nml=nml_o, iostat=ios)
    if (ios /= 0) error stop 55
    if (o(1)%in(1)%a /= 1 .or. trim(o(1)%in(1)%b) /= 'aa') error stop 56
    if (o(1)%in(2)%a /= 99 .or. trim(o(1)%in(2)%b) /= 'bb') error stop 57
    if (o(1)%z /= 10) error stop 58
    if (o(2)%in(1)%a /= 3 .or. trim(o(2)%in(1)%b) /= 'zz') error stop 59
    if (o(2)%in(2)%a /= 4 .or. trim(o(2)%in(2)%b) /= 'dd') error stop 60
    if (o(2)%z /= 20) error stop 61

    deallocate(pa)
    print *, "ok"
end program namelist_53
