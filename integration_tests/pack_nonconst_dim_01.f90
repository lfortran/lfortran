module m_pack_nonconst_dim_01
    implicit none
    integer, save :: n = 5
contains
    subroutine pack_with_mod_spread(x, mask)
        real(8), intent(inout) :: x(:)
        logical, intent(in) :: mask(:)
        x = pack(x, mask, spread(0.0d0, 1, n))
    end subroutine

    subroutine pack_with_dummy_dim(x, mask, v, m)
        integer, intent(in) :: m
        real(8), intent(inout) :: x(m)
        logical, intent(in) :: mask(m)
        real(8), intent(in) :: v(m)
        x = pack(x, mask, v)
    end subroutine

    subroutine pack_int_with_dummy_spread(a, mask, m)
        integer, intent(in) :: m
        integer, intent(inout) :: a(:)
        logical, intent(in) :: mask(:)
        a = pack(a, mask, spread(-1, 1, m))
    end subroutine

    subroutine pack_with_local_dim(x, mask, val)
        real(8), intent(inout) :: x(:)
        logical, intent(in) :: mask(:)
        real(8), intent(in) :: val
        integer :: k
        k = size(x)
        x = pack(x, mask, spread(val, 1, k))
    end subroutine

    subroutine pack_with_local_param(x, mask, val)
        integer, parameter :: p = 5
        real(8), intent(inout) :: x(p)
        logical, intent(in) :: mask(p)
        real(8), intent(in) :: val
        x = pack(x, mask, spread(val, 1, p))
    end subroutine

    subroutine unpack_with_mod_dim(v, mask, res)
        real(8), intent(in) :: v(:)
        logical, intent(in) :: mask(n)
        real(8), intent(out) :: res(n)
        res = unpack(v, mask, 0.0d0)
    end subroutine

    subroutine spread_standalone_mod(res)
        real(8), intent(out) :: res(:)
        res = spread(2.5d0, 1, n)
    end subroutine
end module

program pack_nonconst_dim_01
    use m_pack_nonconst_dim_01
    implicit none
    real(8) :: x(5), v(5), res(5)
    integer :: a(5)
    logical :: mask(5)

    mask = [.true., .false., .true., .false., .true.]

    x = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call pack_with_mod_spread(x, mask)
    if (any(abs(x - [1.0d0, 3.0d0, 5.0d0, 0.0d0, 0.0d0]) > 1d-12)) error stop 1

    x = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    v = [10.0d0, 20.0d0, 30.0d0, 40.0d0, 50.0d0]
    call pack_with_dummy_dim(x, mask, v, 5)
    if (any(abs(x - [1.0d0, 3.0d0, 5.0d0, 40.0d0, 50.0d0]) > 1d-12)) error stop 2

    a = [1, 2, 3, 4, 5]
    call pack_int_with_dummy_spread(a, mask, 5)
    if (any(a /= [1, 3, 5, -1, -1])) error stop 3

    x = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call pack_with_local_dim(x, mask, 9.0d0)
    if (any(abs(x - [1.0d0, 3.0d0, 5.0d0, 9.0d0, 9.0d0]) > 1d-12)) error stop 4

    x = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call pack_with_local_param(x, mask, 7.0d0)
    if (any(abs(x - [1.0d0, 3.0d0, 5.0d0, 7.0d0, 7.0d0]) > 1d-12)) error stop 5

    call unpack_with_mod_dim([1.0d0, 3.0d0, 5.0d0], mask, res)
    if (any(abs(res - [1.0d0, 0.0d0, 3.0d0, 0.0d0, 5.0d0]) > 1d-12)) error stop 6

    call spread_standalone_mod(res)
    if (any(abs(res - [2.5d0, 2.5d0, 2.5d0, 2.5d0, 2.5d0]) > 1d-12)) error stop 7

    print *, "ok"
end program
