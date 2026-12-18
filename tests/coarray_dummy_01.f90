! Coarray dummy arguments. The caller passes each coarray dummy a hidden
! handle argument: the actual's handle. A nonallocatable dummy may be
! associated with a subobject of the actual (here a noncontiguous section),
! so on entry the procedure creates an alias of that handle, with the
! dummy's cobounds and the offset of the dummy's first element, and
! destroys it on return. An allocatable dummy uses the handle as it is.
module coarray_dummy_01_m
    implicit none
contains
    subroutine get_put(x, s, img)
        integer, intent(inout) :: x(:)[*]
        integer, intent(inout) :: s[*]
        integer, intent(in) :: img
        integer :: v(2)
        v = x(1:3:2)[img]
        x(2)[img] = v(1) + v(2)
        s[img] = sum(v)
    end subroutine

    subroutine put_alloc(y, img)
        integer, allocatable, intent(inout) :: y(:)[:]
        integer, intent(in) :: img
        y(2)[img] = -y(1)
    end subroutine
end module

program coarray_dummy_01
    use coarray_dummy_01_m
    implicit none
    integer :: a(10)[*], s[*], i, n
    integer, allocatable :: b(:)[:]
    n = num_images()
    a = [(i, i = 1, 10)]
    s = 0
    allocate(b(2)[*])
    b = this_image()
    sync all
    if (this_image() == 1) then
        call get_put(a(1:10:2), s, n)
        call put_alloc(b, n)
    end if
    sync all
    if (this_image() == n) then
        if (a(3) /= 6 .or. count(a /= [(i, i = 1, 10)]) /= 1) error stop 1
        if (s /= 6) error stop 2
        if (b(2) /= -1) error stop 3
    end if
    sync all
    if (this_image() == 1) print *, "ok"
end program
