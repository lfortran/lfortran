! Whole-object positional namelist READ of extended derived types must assign
! parent components before child components in declaration order
! (F2018 13.11.3.1 / 13.11.4.1).
! Not labelled gfortran: GFortran fails whole-object positional namelist READ
! of extended derived types with "Cannot match namelist object name".
program namelist_54
    implicit none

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

    type :: empty_base_t
    end type
    type, extends(empty_base_t) :: from_empty_t
        real    :: r = 0.0
        integer :: k = 0
    end type

    type(child_t)      :: ch
    type(from_empty_t) :: fe
    namelist /nam_ext/ ch, fe

    character(len=200) :: buf(6)
    integer :: ios

    buf = ''
    buf(1) = "&nam_ext"
    buf(2) = "  ch = 11, 2.5, 'parent', .true., 33, 4.75"
    buf(3) = "  fe = 6.25, 99"
    buf(4) = "/"
    read(buf, nml=nam_ext, iostat=ios)
    if (ios /= 0) error stop 1
    if (ch%z_gp /= 11) error stop 2
    if (abs(ch%m_gp - 2.5) > 1.0e-6) error stop 3
    if (trim(ch%y_par) /= 'parent') error stop 4
    if (ch%b_par .neqv. .true.) error stop 5
    if (ch%a_ch /= 33) error stop 6
    if (abs(ch%x_ch - 4.75) > 1.0e-6) error stop 7
    if (abs(fe%r - 6.25) > 1.0e-6) error stop 8
    if (fe%k /= 99) error stop 9

    print *, "ok"
end program namelist_54
