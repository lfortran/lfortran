module inquire_24_mod
    use iso_fortran_env, only: real32, real64
    implicit none

    type :: t_mat
        real(real64), allocatable :: data_r(:,:)
        complex(real64), allocatable :: data_c(:,:)
    end type t_mat

contains

    elemental real(real32) function to_r32(x)
        real(real64), intent(in) :: x
        to_r32 = real(x, real32)
    end function to_r32

    subroutine check_assumed_shape(a, c)
        real(real64), intent(in) :: a(:,:)
        complex(real64), intent(in) :: c(:,:)
        integer, parameter :: rk = kind(1.0)
        integer :: n1, n2, n3, n4

        inquire(iolength=n1) real(a)
        if (n1 /= size(a) * rk) error stop 1

        inquire(iolength=n2) real(a, kind=real64)
        if (n2 /= size(a) * 8) error stop 2

        inquire(iolength=n3) cmplx(c)
        if (n3 /= size(c) * (2 * rk)) error stop 3

        inquire(iolength=n4) cmplx(c, kind=real64)
        if (n4 /= size(c) * 16) error stop 4
    end subroutine check_assumed_shape

    subroutine check_struct_components(m)
        type(t_mat), intent(in) :: m
        integer, parameter :: rk = kind(1.0)
        integer :: n1, n2

        inquire(iolength=n1) m%data_r, real(m%data_r)
        if (n1 /= size(m%data_r) * (8 + rk)) error stop 5

        inquire(iolength=n2) m%data_c, cmplx(m%data_c)
        if (n2 /= size(m%data_c) * (16 + 2 * rk)) error stop 6
    end subroutine check_struct_components

end module inquire_24_mod

program inquire_24
    use iso_fortran_env, only: real32, real64
    use inquire_24_mod
    implicit none

    integer, parameter :: rk = kind(1.0)
    real(real64), allocatable :: zr(:,:)
    complex(real64), allocatable :: zc(:,:)
    character(len=5), allocatable :: s(:)
    type(t_mat) :: m
    integer :: n

    allocate(zr(2, 3), zc(2, 3))
    zr = 1.0_real64
    zc = (1.0_real64, 2.0_real64)

    inquire(iolength=n) zr, real(zr)
    if (n /= 6 * (8 + rk)) error stop 10

    inquire(iolength=n) zc, cmplx(zc)
    if (n /= 6 * (16 + 2 * rk)) error stop 11

    inquire(iolength=n) sin(zr)
    if (n /= 6 * 8) error stop 12

    inquire(iolength=n) to_r32(zr)
    if (n /= 6 * 4) error stop 13

    inquire(iolength=n) zr + 1.0_real64
    if (n /= 6 * 8) error stop 14

    call check_assumed_shape(zr, zc)

    allocate(m%data_r(3, 2), m%data_c(3, 2))
    m%data_r = 2.0_real64
    m%data_c = (2.0_real64, 3.0_real64)
    call check_struct_components(m)

    allocate(s(3))
    s = "  abc"
    inquire(iolength=n) adjustl(s)
    if (n /= 15) error stop 15

    print *, "ok"
end program inquire_24
