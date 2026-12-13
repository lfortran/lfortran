! Regression test: a DIMENSION statement before the type declaration applies
! only to the scope that recorded it, not to a derived-type component of the
! same name (J3/24-007 19.3.1; #18211).
module attr_dim_09_m
    implicit none
    dimension :: y(3)
    type :: m_scalar
        integer :: y
    end type m_scalar
    type :: m_array
        real :: y(2)
    end type m_array
    real :: y
contains
    subroutine sub(a)
        dimension :: a(2)
        type :: local_t
            integer :: a
        end type local_t
        real, intent(inout) :: a
        type(local_t) :: lt
        lt%a = 7
        a(1) = real(lt%a)
        a(2) = 8.0
    end subroutine sub
end module attr_dim_09_m

program attr_dim_09
    use attr_dim_09_m
    implicit none
    dimension :: x(3)
    target :: z
    type :: t_before
        integer :: x
        integer :: z
    end type t_before
    integer :: x
    real :: z
    real, pointer :: pz
    type :: t_after
        integer :: x
    end type t_after
    type(t_before) :: vb
    type(t_after) :: va
    type(m_scalar) :: ms
    type(m_array) :: ma
    real :: arr(2)

    x = 1
    z = 2.5
    pz => z
    vb%x = 5
    vb%z = 11
    va%x = 9
    ms%y = 42
    ma%y = [10.0, 20.0]
    y = [1.0, 2.0, 3.0]
    call sub(arr)

    if (size(x) /= 3) error stop 1
    if (sum(x) /= 3) error stop 2
    if (vb%x /= 5) error stop 3
    if (va%x /= 9) error stop 4
    if (ms%y /= 42) error stop 5
    if (abs(sum(ma%y) - 30.0) > 1e-6) error stop 6
    if (abs(sum(y) - 6.0) > 1e-6) error stop 7
    if (abs(arr(1) - 7.0) > 1e-6 .or. abs(arr(2) - 8.0) > 1e-6) error stop 8
    if (vb%z /= 11 .or. abs(pz - 2.5) > 1e-6) error stop 9
    print *, sum(x), vb%x, vb%z, va%x, ms%y, sum(ma%y), sum(y), arr, pz
end program attr_dim_09
