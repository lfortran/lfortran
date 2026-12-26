module openmp_do_private_03_m
implicit none
integer :: work(1000)
contains

    subroutine fill(n, x, y, i, m)
    ! Explicit-shape and assumed-size dummies, like in FORTRAN 77 codes
    integer, intent(in) :: n, i
    integer, intent(inout) :: x(n), y(2,*)
    integer, intent(out) :: m
    integer :: k
    m = n
    do k = 1, n
        x(k) = i
        y(2,k) = -i
    end do
    end subroutine

    subroutine orphaned(n, a, b, bad)
    ! The threads share the module array and the actual arguments
    integer, intent(in) :: n
    integer, intent(inout) :: a(n), b(0:)
    integer, intent(inout) :: bad
    integer :: i, k
    !$omp do private(a, b, work, k) reduction(+:bad)
    do i = 1, 200
        a = i
        b = 2*i
        work = 3*i
        do k = 1, 10
            if (any(a /= i)) bad = bad + 1
            if (any(b /= 2*i)) bad = bad + 1
            if (any(work /= 3*i)) bad = bad + 1
        end do
        if (lbound(b, 1) /= 0) bad = bad + 1
    end do
    !$omp end do
    end subroutine

end module

program openmp_do_private_03
! The private and firstprivate arrays of a do, sections or single construct
! nested in a parallel region are copies of the thread: the construct never
! writes the shared originals
use openmp_do_private_03_m
implicit none
integer, parameter :: n = 1000
integer :: x(n), y(2,n), f(-1:2), i, j, k, m, bad, r1, r2, r3
integer, allocatable :: al(:,:)
real(8) :: s(4)
logical :: l(3)
complex :: c(2)

! Whole arrays, elements, and arrays passed to a procedure
x = -1
y = -2
s = -3
l = .true.
c = (1, 2)
bad = 0
!$omp parallel num_threads(4)
!$omp do private(x, y, s, l, c, k, m) reduction(+:bad)
do i = 1, 1000
    s(1) = i
    s(2:4) = 2*i
    l = .false.
    c = cmplx(i, -i)
    call fill(n, x, y, i, m)
    do k = 1, m
        if (x(k) /= i) bad = bad + 1
        if (y(2,k) /= -i) bad = bad + 1
    end do
    if (s(1) /= i .or. s(4) /= 2*i) bad = bad + 1
    if (any(l)) bad = bad + 1
    if (any(c /= cmplx(i, -i))) bad = bad + 1
end do
!$omp end do
!$omp end parallel
print *, bad
if (bad /= 0) error stop "do private arrays are shared by the threads"
if (any(x /= -1) .or. any(y /= -2)) error stop "do private(x, y) modified the originals"
if (any(s /= -3)) error stop "do private(s) modified s"
if (.not. all(l)) error stop "do private(l) modified l"
if (any(c /= (1, 2))) error stop "do private(c) modified c"

! firstprivate copies start from the original, with its bounds; the schedule
! clauses use another lowering, and the construct runs more than once
f = [10, 20, 30, 40]
allocate(al(2:3,0:4))
al = 7
bad = 0
!$omp parallel num_threads(4) private(j)
do j = 1, 5
    !$omp do firstprivate(f, al) schedule(dynamic, 3) reduction(+:bad)
    do i = 1, 100
        if (lbound(f, 1) /= -1 .or. ubound(f, 1) /= 2) bad = bad + 1
        if (mod(f(-1), 100) /= 10 .or. mod(f(2), 100) /= 40) bad = bad + 1
        if (lbound(al, 1) /= 2 .or. ubound(al, 2) /= 4) bad = bad + 1
        if (mod(al(3,4), 100) /= 7) bad = bad + 1
        f = f + 100
        al = al + 100
    end do
    !$omp end do
end do
!$omp end parallel
print *, bad
if (bad /= 0) error stop "wrong do firstprivate copies"
if (any(f /= [10, 20, 30, 40])) error stop "do firstprivate(f) modified f"
if (any(al /= 7)) error stop "do firstprivate(al) modified al"

! sections and single
r1 = 0
r2 = 0
r3 = 0
!$omp parallel num_threads(4) shared(r1, r2, r3)
!$omp sections private(x) firstprivate(f)
!$omp section
x = 1
f(0) = f(0) + 1
r1 = sum(x) + f(0)
!$omp section
x = 2
f(1) = f(1) + 1
r2 = sum(x) + f(1)
!$omp end sections
!$omp single private(x) firstprivate(al)
x = 3
al(2,0) = al(2,0) + 1
r3 = sum(x) + sum(al)
!$omp end single
!$omp end parallel
print *, r1, r2, r3
if (r1 /= n + 21) error stop "r1"
if (r2 /= 2*n + 31) error stop "r2"
if (r3 /= 3*n + 71) error stop "r3"
if (any(x /= -1)) error stop "sections or single private(x) modified x"
if (any(f /= [10, 20, 30, 40])) error stop "sections firstprivate(f) modified f"
if (any(al /= 7)) error stop "single firstprivate(al) modified al"

! Orphaned do: called by the threads of a region, and by one thread
work = -4
bad = 0
!$omp parallel num_threads(4) shared(x, f, bad)
call orphaned(n, x, f, bad)
!$omp end parallel
call orphaned(n, x, f, bad)
print *, bad
if (bad /= 0) error stop "orphaned do private arrays are shared by the threads"
if (any(x /= -1) .or. any(work /= -4)) error stop "orphaned do private modified the originals"
if (any(f /= [10, 20, 30, 40])) error stop "orphaned do private(b) modified f"
end program
