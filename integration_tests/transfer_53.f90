! `transfer(array_source, scalar_mold)` where source array and scalar mold
! share the same element type (#16259).
program transfer_53
    use iso_fortran_env, only: int8, int32
    implicit none

    type :: pair
        integer :: a, b
    end type pair

    real :: v(4), t
    real, allocatable :: ra(:)
    integer(int8), allocatable :: b(:)
    integer(int8) :: n
    integer :: iv(3), k
    logical :: lv(2), flag
    complex :: zv(2), z
    type(pair) :: pt(2), p

    ! 1. Fixed-size real array -> scalar real mold
    v = [1.5, 2.5, 3.5, 4.5]
    t = transfer(v, 1.0)
    if (t /= 1.5) error stop 1

    ! 2. Allocatable integer(int8) array -> scalar integer(int8) mold
    allocate(b(1))
    b = 120_int8
    n = transfer(b, n)
    if (n /= 120_int8) error stop 2
    deallocate(b)

    ! 3. Allocatable real array with non-default lower bound
    allocate(ra(-2:1))
    ra = [10.0, 20.0, 30.0, 40.0]
    t = transfer(ra, 0.0)
    if (t /= 10.0) error stop 3
    deallocate(ra)

    ! 4. Assumed-shape dummy array (whole array and section)
    call check_assumed(v, 1.5)
    call check_assumed(v(2:4), 2.5)

    ! 5. Integer, logical, and complex arrays -> same-type scalar mold
    iv = [42, 43, 44]
    k = transfer(iv, 0)
    if (k /= 42) error stop 4

    lv = [.true., .false.]
    flag = transfer(lv, .false.)
    if (.not. flag) error stop 5

    zv = [(1.25, -2.5), (3.0, 4.0)]
    z = transfer(zv, (0.0, 0.0))
    if (z /= (1.25, -2.5)) error stop 6

    ! 6. Derived-type array -> same derived-type scalar mold
    pt(1) = pair(7, 8)
    pt(2) = pair(9, 10)
    p = transfer(pt, p)
    if (p%a /= 7 .or. p%b /= 8) error stop 7

    ! 7. Array section directly in transfer()
    t = transfer(v(3:4), 0.0)
    if (t /= 3.5) error stop 8

    print *, "ok"
contains
    subroutine check_assumed(arr, expected)
        real, intent(in) :: arr(:)
        real, intent(in) :: expected
        real :: res
        res = transfer(arr, 0.0)
        if (res /= expected) error stop 9
    end subroutine check_assumed
end program transfer_53
