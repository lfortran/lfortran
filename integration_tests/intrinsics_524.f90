program intrinsics_524
    implicit none
    complex(8), allocatable :: a(:), s
    complex(8), target :: t(2)
    complex(8), pointer :: p1(:), p2(:,:)
    real(8), allocatable :: psr(:,:), r1(:)
    integer, pointer :: k(:)

    ! 1D allocatable complex(8) array with dconjg and dimag
    allocate(a(2))
    a = [(1.0d0, 2.0d0), (3.0d0, -4.0d0)]
    if (any(abs(dconjg(a) - [(1.0d0, -2.0d0), (3.0d0, 4.0d0)]) > 1.0d-12)) error stop
    if (any(abs(dimag(a) - [2.0d0, -4.0d0]) > 1.0d-12)) error stop
    if (abs(sum(dimag(a)) - (-2.0d0)) > 1.0d-12) error stop

    ! Allocatable scalar complex(8) with dimag
    allocate(s)
    s = (5.0d0, -6.0d0)
    if (abs(dimag(s) - (-6.0d0)) > 1.0d-12) error stop

    ! 1D pointer to target complex(8) array with dconjg and dimag
    t = (1.0d0, 2.0d0)
    p1 => t
    if (any(abs(dconjg(p1) - (1.0d0, -2.0d0)) > 1.0d-12)) error stop
    if (any(abs(dimag(p1) - 2.0d0) > 1.0d-12)) error stop

    ! 2D pointer complex(8) array with dconjg and dimag
    allocate(p2(2, 2), psr(2, 2))
    p2 = (1.0d0, 2.0d0)
    psr = dble(p2 * dconjg(p2))
    if (any(abs(psr - 5.0d0) > 1.0d-12)) error stop
    if (any(abs(dimag(p2) - 2.0d0) > 1.0d-12)) error stop

    ! Other specific elemental intrinsics on allocatable and pointer arrays
    allocate(r1(3))
    r1 = [-1.0d0, 4.0d0, -9.0d0]
    if (any(abs(dabs(r1) - [1.0d0, 4.0d0, 9.0d0]) > 1.0d-12)) error stop
    if (any(abs(dsqrt(dabs(r1)) - [1.0d0, 2.0d0, 3.0d0]) > 1.0d-12)) error stop

    allocate(k(2))
    k = [-2, 3]
    if (any(iabs(k) /= [2, 3])) error stop

    deallocate(a, s, p2, psr, r1, k)
    print *, "ok"
end program
