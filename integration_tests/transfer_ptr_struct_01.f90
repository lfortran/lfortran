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

    integer, target :: a2d(2, 2), b2d(2, 2)
    type(Foo), target :: f1, f2
    integer, target :: s1, s2

    type(WrapScalarPtr) :: ws, ws2
    type(Wrap2dPtr) :: w2d, w2d2
    type(WrapPolyPtr) :: wp, wp2
    type(WrapUPolyPtr) :: wup, wup2
    integer, allocatable :: wx(:), wy(:)
    integer(int64) :: ix, iy

    a2d = 1; b2d = 2
    f1%x = 1; f2%x = 2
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
end program transfer_ptr_struct_01
