module openmp_threadprivate_09_mod
    implicit none

    type :: work
        integer, allocatable :: v(:)
        character(len=3) :: tag = 'new'
    end type work

    real(8), allocatable :: a(:,:)
    integer, pointer :: p(:) => null()
    character(len=3) :: s = 'abc'
    character(len=2) :: sa(2) = 'xy'
    character(len=:), allocatable :: d
    type(work) :: w
    type(work) :: warr(2)
    type(work) :: unused
    !$omp threadprivate(a, p, s, sa, d, w, warr, unused)

contains

    subroutine check(k, nbad)
        integer, intent(in) :: k
        integer, intent(inout) :: nbad
        character(len=1) :: digit
        integer, save, allocatable :: calls(:)
        !$omp threadprivate(calls)
        digit = achar(iachar('0') + k)
        if (.not. allocated(calls)) allocate(calls(k + 1), source=0)
        calls = calls + 1
        if (size(calls) /= k + 1 .or. sum(calls) /= calls(1)*(k + 1)) nbad = nbad + 1
        if (size(a, 2) /= k + 1 .or. any(a /= k)) nbad = nbad + 1
        if (size(p) /= k + 1 .or. any(p /= k)) nbad = nbad + 1
        if (s /= digit .or. sa(1) /= 'xy' .or. sa(2) /= digit) nbad = nbad + 1
        if (len(d) /= k + 1 .or. d /= repeat(digit, k + 1)) nbad = nbad + 1
        if (size(w%v) /= k + 1 .or. any(w%v /= k) .or. w%tag /= digit) nbad = nbad + 1
        if (any(warr(2)%v /= k) .or. warr(1)%tag /= 'new') nbad = nbad + 1
    end subroutine check

end module openmp_threadprivate_09_mod
