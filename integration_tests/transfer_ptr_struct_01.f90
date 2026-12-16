program transfer_ptr_struct_01
    use iso_fortran_env, only: int64
    implicit none

    type :: Foo
        integer :: x
    end type Foo

    type :: WrapScalarPtr
        integer, pointer :: item => null()
    end type WrapScalarPtr

    type :: Wrap2dPtr
        integer, pointer :: item(:,:) => null()
    end type Wrap2dPtr

    type :: WrapPolyPtr
        class(Foo), pointer :: item => null()
    end type WrapPolyPtr

    type :: WrapUPolyPtr
        class(*), pointer :: item => null()
    end type WrapUPolyPtr

    type :: WrapPolyArrPtr
        class(Foo), pointer :: item(:) => null()
    end type WrapPolyArrPtr

    type :: WrapUPolyArrPtr
        class(*), pointer :: item(:) => null()
    end type WrapUPolyArrPtr

    type :: OuterNested
        integer(int64) :: tag
        type(Wrap2dPtr) :: inner
    end type OuterNested

    integer, target :: a2d(2, 2), b2d(2, 2)
    integer, target :: a1d(2), b1d(2)
    type(Foo), target :: f1, f2, fa(2), fb(2)
    integer, target :: s1, s2

    type(WrapScalarPtr) :: ws, ws2
    type(Wrap2dPtr) :: w2d, w2d2
    type(WrapPolyPtr) :: wp, wp2
    type(WrapUPolyPtr) :: wup, wup2
    type(WrapPolyArrPtr) :: wpa, wpa2
    type(WrapUPolyArrPtr) :: wupa, wupa2
    type(OuterNested) :: o1, o2
    integer, allocatable :: wx(:), wy(:), sx(:), sy(:)
    integer(int64) :: ix, iy
    integer :: n

    a2d = 1; b2d = 2
    a1d = 1; b1d = 2
    f1%x = 1; f2%x = 2
    fa%x = 1; fb%x = 2
    s1 = 1; s2 = 2

    ! 1. Scalar pointer wrapper
    ws%item => s1
    wx = transfer(ws, [1])
    ws%item => s2
    wy = transfer(ws, [1])
    if (all(wx == wy)) error stop 1
    ws2%item => s2
    wx = transfer(ws2, [1])
    if (.not. all(wx == wy)) error stop 2

    ! 2. 2D array pointer wrapper (reused wrapper + distinct wrappers + scalar mold + null)
    w2d%item => a2d
    wx = transfer(w2d, [1])
    ix = transfer(w2d, 0_int64)
    w2d%item => b2d
    wy = transfer(w2d, [1])
    iy = transfer(w2d, 0_int64)
    if (all(wx == wy)) error stop 3
    if (ix == iy) error stop 4
    w2d2%item => b2d
    wx = transfer(w2d2, [1])
    if (.not. all(wx == wy)) error stop 5
    w2d%item => null()
    w2d2%item => null()
    wx = transfer(w2d, [1])
    wy = transfer(w2d2, [1])
    if (.not. all(wx == wy)) error stop 6

    ! 3. Polymorphic pointer wrapper
    wp%item => f1
    wx = transfer(wp, [1])
    ix = transfer(wp, 0_int64)
    wp%item => f2
    wy = transfer(wp, [1])
    iy = transfer(wp, 0_int64)
    if (all(wx == wy)) error stop 7
    if (ix == iy) error stop 8
    wp2%item => f2
    wx = transfer(wp2, [1])
    if (.not. all(wx == wy)) error stop 9
    wp%item => null()
    wp2%item => null()
    wx = transfer(wp, [1])
    wy = transfer(wp2, [1])
    if (.not. all(wx == wy)) error stop 10

    ! 4. Unlimited polymorphic pointer wrapper
    wup%item => s1
    wx = transfer(wup, [1])
    ix = transfer(wup, 0_int64)
    wup%item => s2
    wy = transfer(wup, [1])
    iy = transfer(wup, 0_int64)
    if (all(wx == wy)) error stop 11
    if (ix == iy) error stop 12
    wup2%item => s2
    wx = transfer(wup2, [1])
    if (.not. all(wx == wy)) error stop 13
    wup%item => null()
    wup2%item => null()
    wx = transfer(wup, [1])
    wy = transfer(wup2, [1])
    if (.not. all(wx == wy)) error stop 14

    ! 5. Polymorphic array pointer wrapper
    wpa%item => fa
    wx = transfer(wpa, [1])
    ix = transfer(wpa, 0_int64)
    wpa%item => fb
    wy = transfer(wpa, [1])
    iy = transfer(wpa, 0_int64)
    if (all(wx == wy)) error stop 15
    if (ix == iy) error stop 16
    wpa2%item => fb
    wx = transfer(wpa2, [1])
    if (.not. all(wx == wy)) error stop 17
    wpa%item => null()
    wpa2%item => null()
    wx = transfer(wpa, [1])
    wy = transfer(wpa2, [1])
    if (.not. all(wx == wy)) error stop 18

    ! 6. Unlimited polymorphic array pointer wrapper
    wupa%item => a1d
    wx = transfer(wupa, [1])
    ix = transfer(wupa, 0_int64)
    wupa%item => b1d
    wy = transfer(wupa, [1])
    iy = transfer(wupa, 0_int64)
    if (all(wx == wy)) error stop 19
    if (ix == iy) error stop 20
    wupa2%item => b1d
    wx = transfer(wupa2, [1])
    if (.not. all(wx == wy)) error stop 21
    wupa%item => null()
    wupa2%item => null()
    wx = transfer(wupa, [1])
    wy = transfer(wupa2, [1])
    if (.not. all(wx == wy)) error stop 22

    ! 7. Nested derived-type wrapper containing an indirect pointer member
    o1%tag = 11_int64
    o1%inner%item => a2d
    wx = transfer(o1, [1])
    o1%inner%item => b2d
    wy = transfer(o1, [1])
    if (all(wx == wy)) error stop 23
    o2%tag = 11_int64
    o2%inner%item => b2d
    wx = transfer(o2, [1])
    if (.not. all(wx == wy)) error stop 24
    o1%inner%item => null()
    o2%inner%item => null()
    wx = transfer(o1, [1])
    wy = transfer(o2, [1])
    if (.not. all(wx == wy)) error stop 25

    ! 8. Whole-array scalar-source BitCast memcpy path (ArraySection target & runtime size)
    w2d%item => a2d
    sx = transfer(w2d, [1])
    sy = transfer(w2d, [1])
    sx(1:size(sx)) = transfer(w2d, [1])
    w2d%item => b2d
    sy(1:size(sy)) = transfer(w2d, [1])
    if (all(sx == sy)) error stop 26
    w2d2%item => b2d
    sx(1:size(sx)) = transfer(w2d2, [1])
    if (.not. all(sx == sy)) error stop 27

    n = 2
    w2d%item => a2d
    wx = transfer(w2d, [1], size=n)
    w2d%item => b2d
    wy = transfer(w2d, [1], size=n)
    if (all(wx == wy)) error stop 28
    w2d2%item => b2d
    wx = transfer(w2d2, [1], size=n)
    if (.not. all(wx == wy)) error stop 29
end program transfer_ptr_struct_01
