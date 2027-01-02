program coarrays_152
    ! The size of a coarray of an extended type includes the components that
    ! the type inherits, both where it is allocated and where it is copied.
    implicit none
    type :: base
        integer :: p(100)
    end type
    type, extends(base) :: child
        integer :: k
    end type
    type, extends(child) :: grandchild
        real(8) :: r
    end type
    type :: holder
        type(child) :: c
    end type

    type(child) :: x[*], y[*], d(3)[*], tmp, tmps(3)
    type(grandchild) :: g[*], gtmp
    type(holder) :: h[*], htmp
    type(child), allocatable :: a[:], b(:)[:]
    integer :: i, me

    me = this_image()
    allocate(a[*], b(2)[*])

    x%p = me
    x%k = 10 + me
    y%p = 20 + me
    y%k = 30 + me
    do i = 1, 3
        d(i)%p = 100*i + me
        d(i)%k = 1000*i + me
    end do
    g%p = 40 + me
    g%k = 50 + me
    g%r = 60 + me
    h%c%p = 70 + me
    h%c%k = 80 + me
    a%p = 90 + me
    a%k = 91 + me
    do i = 1, 2
        b(i)%p = 200*i + me
        b(i)%k = 2000*i + me
    end do
    sync all

    ! No coarray overwrites another one.
    if (any(x%p /= me) .or. x%k /= 10 + me) error stop 1
    if (any(y%p /= 20 + me) .or. y%k /= 30 + me) error stop 2
    do i = 1, 3
        if (any(d(i)%p /= 100*i + me) .or. d(i)%k /= 1000*i + me) error stop 3
    end do
    if (any(g%p /= 40 + me) .or. g%k /= 50 + me) error stop 4
    if (abs(g%r - (60 + me)) > 1e-12_8) error stop 5
    if (any(h%c%p /= 70 + me) .or. h%c%k /= 80 + me) error stop 6
    if (any(a%p /= 90 + me) .or. a%k /= 91 + me) error stop 7
    do i = 1, 2
        if (any(b(i)%p /= 200*i + me) .or. b(i)%k /= 2000*i + me) error stop 8
    end do

    ! A whole object is copied from image 1.
    tmp = x[1]
    if (any(tmp%p /= 1) .or. tmp%k /= 11) error stop 9
    tmp = d(3)[1]
    if (any(tmp%p /= 301) .or. tmp%k /= 3001) error stop 10
    tmps = d(:)[1]
    do i = 1, 3
        if (any(tmps(i)%p /= 100*i + 1) .or. tmps(i)%k /= 1000*i + 1) error stop 11
    end do
    gtmp = g[1]
    if (any(gtmp%p /= 41) .or. gtmp%k /= 51) error stop 12
    if (abs(gtmp%r - 61) > 1e-12_8) error stop 13
    htmp = h[1]
    if (any(htmp%c%p /= 71) .or. htmp%c%k /= 81) error stop 14
    tmp = a[1]
    if (any(tmp%p /= 91) .or. tmp%k /= 92) error stop 15
    tmp = b(2)[1]
    if (any(tmp%p /= 401) .or. tmp%k /= 4001) error stop 16

    ! A whole object is copied to image 1.
    sync all
    if (me == num_images()) then
        tmp%p = 7
        tmp%k = 8
        x[1] = tmp
    end if
    sync all
    if (me == 1) then
        if (any(x%p /= 7) .or. x%k /= 8) error stop 17
    end if
    print *, "ok"
end program
