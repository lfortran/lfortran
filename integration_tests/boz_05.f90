program boz_05
    use, intrinsic :: iso_fortran_env, only: real32, real64
    implicit none

    type :: holder_t
        real(real32) :: r
        real(real32) :: w(2)
    end type

    real(real32), target :: r4, w4(2)
    real(real64) :: r8, w8(2)
    real(real32), allocatable :: s4, a4(:)
    real(real64), allocatable :: a8(:)
    real(real32), pointer :: p4, pa4(:)
    real(real32) :: init_w4(2) = z'40000000'
    type(holder_t) :: h

    ! Scalar and fixed-size array (real32): 0x40000000 == 2.0_real32
    r4 = z'40000000'
    w4 = z'40000000'
    if (r4 /= 2.0_real32) error stop 1
    if (any(w4 /= 2.0_real32)) error stop 2

    ! Scalar and fixed-size array (real64): 0x4000000000000000 == 2.0_real64
    r8 = z'4000000000000000'
    w8 = z'4000000000000000'
    if (r8 /= 2.0_real64) error stop 3
    if (any(w8 /= 2.0_real64)) error stop 4

    ! Allocatable scalar and allocatable arrays (real32 & real64)
    allocate(s4, a4(3), a8(3))
    s4 = z'40000000'
    a4 = z'40000000'
    a8 = z'4000000000000000'
    if (s4 /= 2.0_real32) error stop 5
    if (any(a4 /= 2.0_real32)) error stop 6
    if (any(a8 /= 2.0_real64)) error stop 7

    ! Array section and array element: 0x40400000 == 3.0_real32, 0x40800000 == 4.0_real32
    w4(1:2) = z'40400000'
    if (any(w4 /= 3.0_real32)) error stop 8
    w4(2) = z'40800000'
    if (w4(1) /= 3.0_real32 .or. w4(2) /= 4.0_real32) error stop 9

    ! Derived-type scalar and array components
    h%r = z'40000000'
    h%w = z'40400000'
    if (h%r /= 2.0_real32) error stop 10
    if (any(h%w /= 3.0_real32)) error stop 11

    ! Pointers to scalar and array: 0x40a00000 == 5.0_real32
    p4 => r4
    pa4 => w4
    p4 = z'40800000'
    pa4 = z'40a00000'
    if (r4 /= 4.0_real32) error stop 12
    if (any(w4 /= 5.0_real32)) error stop 13

    ! Masked WHERE assignment: 0x40c00000 == 6.0_real32
    where ([.true., .false.]) w4 = z'40c00000'
    if (w4(1) /= 6.0_real32 .or. w4(2) /= 5.0_real32) error stop 14

    ! Binary and octal BOZ constants: 0x40000000 == 2.0_real32
    w4 = b'01000000000000000000000000000000'
    if (any(w4 /= 2.0_real32)) error stop 15
    w4 = o'10000000000'
    if (any(w4 /= 2.0_real32)) error stop 16

    ! Array declaration initialization with scalar BOZ
    if (any(init_w4 /= 2.0_real32)) error stop 17

    ! Function result assignment
    if (boz_fn() /= 2.0_real32) error stop 18

    print *, r4, w4, w8

contains

    function boz_fn()
        real(real32) :: boz_fn
        boz_fn = z'40000000'
    end function

end program boz_05
