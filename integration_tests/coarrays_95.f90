! Coarray dummy arguments: a dummy's own cobounds and corank, subobject
! actual arguments (contiguous or not), nonallocatable actual arguments,
! explicit-shape dummies, optional dummies, procedure pointers and dummy
! procedures.
module coarrays_95_m
    implicit none
    abstract interface
        subroutine getter(c, img, v)
            integer, intent(in) :: c(:)[*]
            integer, intent(in) :: img
            integer, intent(out) :: v
        end subroutine
    end interface
contains
    ! The dummy's cobounds, not the actual's, select the image.
    subroutine first_of(c, v, lco)
        integer, intent(in) :: c(:)[0:*]
        integer, intent(out) :: v(:)
        integer, intent(out) :: lco
        lco = lcobound(c, 1)
        v = c(:)[0]
    end subroutine

    ! A corank-2 dummy of a corank-1 actual.
    subroutine corank2(c, v, img)
        integer, intent(in) :: c(:)[2, *]
        integer, intent(out) :: v
        integer, intent(out) :: img
        v = c(1)[2, 1]
        img = image_index(c, [2, 1])
    end subroutine

    ! Assumed shape: the actual may be noncontiguous.
    subroutine get3(x, img, v)
        integer, intent(in) :: x(:)[*]
        integer, intent(in) :: img
        integer, intent(out) :: v(3)
        v = x(1:3)[img]
    end subroutine

    subroutine put2(x, img, val)
        integer, intent(inout) :: x(:)[*]
        integer, intent(in) :: img, val
        x(2)[img] = val
    end subroutine

    ! Explicit shape
    subroutine get_explicit(x, img, v)
        integer, intent(in) :: x(3)[*]
        integer, intent(in) :: img
        integer, intent(out) :: v(3)
        v = x(:)[img]
    end subroutine

    ! A nonallocatable dummy passed on to another one.
    subroutine pass_on(x, img, v)
        integer, intent(in) :: x(:)[*]
        integer, intent(in) :: img
        integer, intent(out) :: v(3)
        call get3(x, img, v)
    end subroutine

    integer function count_present(x, img)
        integer, intent(in), optional :: x(:)[*]
        integer, intent(in) :: img
        count_present = -1
        if (present(x)) count_present = x(1)[img]
    end function

    subroutine get_sum(c, img, v)
        integer, intent(in) :: c(:)[*]
        integer, intent(in) :: img
        integer, intent(out) :: v
        v = sum(c(:)[img])
    end subroutine

    subroutine apply(f, c, img, v)
        procedure(getter) :: f
        integer, intent(in) :: c(:)[*]
        integer, intent(in) :: img
        integer, intent(out) :: v
        call f(c, img, v)
    end subroutine
end module

program coarrays_95
    use coarrays_95_m
    implicit none
    integer :: a(10)[*]
    integer, allocatable :: b(:)[:]
    integer :: v(3), w(2), i, n, me, lco, img, s
    procedure(getter), pointer :: p
    me = this_image()
    n = num_images()
    allocate(b(10)[*])
    a = [(100*me + i, i = 1, 10)]
    b = a
    sync all

    call first_of(b(1:2), w, lco)
    if (lco /= 0) error stop 1
    if (any(w /= [101, 102])) error stop 2

    if (n >= 2) then
        call corank2(a, s, img)
        if (img /= 2) error stop 3
        if (s /= 201) error stop 4
    end if

    call get3(b(2:4), n, v)
    if (any(v /= [100*n + 2, 100*n + 3, 100*n + 4])) error stop 5
    call get3(a(1:10:2), n, v)
    if (any(v /= [100*n + 1, 100*n + 3, 100*n + 5])) error stop 6
    call get3(a, 1, v)
    if (any(v /= [101, 102, 103])) error stop 7
    call get_explicit(b(5:7), 1, v)
    if (any(v /= [105, 106, 107])) error stop 8
    call get_explicit(a, n, v)
    if (any(v /= [100*n + 1, 100*n + 2, 100*n + 3])) error stop 9
    call pass_on(a(4:10:3), 1, v)
    if (any(v /= [104, 107, 110])) error stop 10

    if (count_present(a, n) /= 100*n + 1) error stop 11
    if (count_present(img=n) /= -1) error stop 12

    p => get_sum
    call p(b(1:4), 1, s)
    if (s /= 410) error stop 13
    call apply(get_sum, a(1:2), n, s)
    if (s /= 200*n + 3) error stop 14
    sync all

    ! The second element of a(1:10:3) is a(4).
    if (me == 1) call put2(a(1:10:3), n, -1)
    sync all
    if (me == n) then
        if (a(4) /= -1) error stop 15
        if (count(a < 0) /= 1) error stop 16
    end if
    sync all
    if (me == 1) print *, "ok"
end program
