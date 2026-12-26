! The value of a scalar pointer or allocatable component, and of a pointer
! variable, as the argument of SQRT, as DIM= of SIZE, LBOUND and UBOUND, and
! in IS_IOSTAT_END and IS_IOSTAT_EOR.
module pointer_component_value_03_mod
    use iso_fortran_env, only: int64, real64, iostat_end, iostat_eor
    implicit none
    type :: values_t
        real, pointer :: r => null()
        real(real64), pointer :: d => null()
        integer, pointer :: n => null()
        integer(int64), pointer :: n8 => null()
        real, allocatable :: ra
        real(real64), allocatable :: da
        integer, allocatable :: na
    end type
    type :: holder_t
        type(values_t), pointer :: v => null()
    end type
contains
    subroutine roots(s)
        type(values_t), intent(inout) :: s
        if (abs(sqrt(s%r) - 1.5) > 1e-6) error stop 1
        if (abs(sqrt(s%d) - 2.5_real64) > 1e-12_real64) error stop 2
        if (abs(sqrt(s%ra) - 3) > 1e-6) error stop 3
        if (abs(sqrt(s%da) - 4) > 1e-12_real64) error stop 4
        if (abs(sqrt(s%r*4) - 3) > 1e-6) error stop 5
        s%r = sqrt(s%r)
        if (abs(s%r - 1.5) > 1e-6) error stop 6
    end subroutine

    subroutine bounds(s, a)
        type(values_t), intent(in) :: s
        real, intent(in) :: a(:, 0:)
        real :: f(2:3, 5:9)
        f = 0
        if (size(a, s%n) /= 3 .or. size(a, s%n8) /= 3) error stop 7
        if (lbound(a, s%n) /= 0 .or. ubound(a, s%n) /= 2) error stop 8
        if (size(a, s%na) /= 2 .or. ubound(a, s%na) /= 2) error stop 9
        if (size(f, s%n) /= 5 .or. lbound(f, s%n) /= 5) error stop 10
        if (ubound(f, s%n) /= 9 .or. ubound(f, s%na) /= 3) error stop 11
    end subroutine

    subroutine status(s)
        type(values_t), intent(inout) :: s
        s%n = iostat_end
        s%na = iostat_eor
        if (.not. is_iostat_end(s%n) .or. is_iostat_end(s%na)) error stop 12
        if (.not. is_iostat_eor(s%na) .or. is_iostat_eor(s%n)) error stop 13
    end subroutine
end module

program pointer_component_value_03
    use pointer_component_value_03_mod
    implicit none
    type(holder_t) :: h
    integer, pointer :: p
    real :: a(2, 3)
    a = 0
    allocate(h%v)
    allocate(h%v%r, h%v%d, h%v%n, h%v%n8, h%v%ra, h%v%da, h%v%na)
    h%v%r = 2.25
    h%v%d = 6.25_real64
    h%v%n = 2
    h%v%n8 = 2
    h%v%ra = 9
    h%v%da = 16
    h%v%na = 1
    call roots(h%v)
    call bounds(h%v, a)
    p => h%v%n
    if (size(a, p) /= 3 .or. ubound(a, p) /= 3) error stop 14
    call status(h%v)
    if (.not. is_iostat_end(p) .or. is_iostat_eor(p)) error stop 15
    print *, "ok"
    deallocate(h%v%r, h%v%d, h%v%n, h%v%n8)
    deallocate(h%v)
end program
