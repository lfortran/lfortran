module openmp_optional_forward_02_mod
    implicit none
contains
    pure subroutine inner_sub(x, side)
        real, intent(in) :: x(:)
        integer, intent(in), optional :: side(:)
        if (present(side)) then
            if (size(side) /= 2) error stop 1
            if (side(1) /= 10 .or. side(2) /= 20) error stop 2
        end if
    end subroutine inner_sub

    pure function compute_scalar(x, side) result(res)
        real, intent(in) :: x(:)
        integer, intent(in), optional :: side(:)
        real :: res(2)
        call inner_sub(x, side=side)
        res = sum(x)
        if (present(side)) then
            res = res + real(side(1))
        end if
    end function compute_scalar

    pure function compute_vector(xt, side) result(xg)
        real, intent(in) :: xt(:,:)
        integer, intent(in), optional :: side(:)
        real, allocatable :: xg(:,:)
        integer :: point, npoint

        npoint = size(xt, 1)
        allocate(xg(npoint, 2), source=0.0)
        do concurrent (point = 1:npoint)
            xg(point, :) = compute_scalar(xt(point, :), side)
        end do
    end function compute_vector

    subroutine dirty_heap(checksum)
        integer(8), intent(out) :: checksum
        integer(8), allocatable :: a(:), b(:), c(:), d(:)
        allocate(a(8), b(8), c(8), d(8))
        a = int(z'1122334455667788', 8)
        b = int(z'1122334455667788', 8)
        c = int(z'1122334455667788', 8)
        d = int(z'1122334455667788', 8)
        checksum = a(1) + b(1) + c(1) + d(1)
        deallocate(a, b, c, d)
    end subroutine dirty_heap
end module openmp_optional_forward_02_mod

program openmp_optional_forward_02
    use openmp_optional_forward_02_mod
    implicit none
    real :: xt(4, 2)
    real, allocatable :: xg(:,:)
    integer, target :: arr(10)
    integer, pointer :: ptr(:)
    integer :: side_val(2)
    integer(8) :: checksum

    ! Dirty heap chunks of descriptor size (64 bytes) so uninitialized
    ! descriptor fields (offset/stride) are non-zero if not cleared.
    call dirty_heap(checksum)
    if (checksum == 0_8) error stop 10

    xt = 1.0

    ! Absent optional array dummy forwarded through OpenMP do concurrent
    xg = compute_vector(xt)
    if (any(abs(xg - 2.0) > 1.0e-5)) error stop 11

    ! Present optional array dummy forwarded through OpenMP do concurrent
    side_val = [10, 20]
    xg = compute_vector(xt, side_val)
    if (any(abs(xg - 12.0) > 1.0e-5)) error stop 12

    ! Pointer associated with a strided non-zero-offset section then => null()
    ! passed to an optional assumed-shape dummy that forwards it further
    arr = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
    ptr => arr(3:9:2)
    ptr => null()
    xg = compute_vector(xt, ptr)
    if (any(abs(xg - 2.0) > 1.0e-5)) error stop 13

    print *, "ok"
end program openmp_optional_forward_02
