! Components of coindexed objects, read and written on other images (#12262)
program coarrays_148
    implicit none
    type :: inner
        real(8) :: r
        integer :: k(3)
    end type
    type :: t
        integer :: val
        integer(8) :: big
        integer :: arr(3)
        type(inner) :: in
    end type
    type(t), save :: x[*]
    type(t), save :: y(0:2)[*]
    type(t), allocatable :: z[:]
    type(inner) :: tmp
    integer :: me, n, next, prev, i

    me = this_image()
    n = num_images()
    next = mod(me, n) + 1
    prev = mod(me - 2 + n, n) + 1
    allocate(z[*])

    x%val = me
    x%big = 10_8 * me
    x%arr = [100*me + 1, 100*me + 2, 100*me + 3]
    x%in%r = 0.5d0 * me
    x%in%k = [200*me + 1, 200*me + 2, 200*me + 3]
    do i = 0, 2
        y(i)%val = 1000*me + i
        y(i)%arr = 0
        y(i)%in%k = 2000*me + i
    end do
    z%val = -me
    sync all

    ! reads
    i = 2
    if (x[next]%val /= next) error stop
    if (x[next]%big /= 10_8 * next) error stop
    if (x[next]%arr(i) /= 100*next + 2) error stop
    if (abs(x[next]%in%r - 0.5d0 * next) > 1d-12) error stop
    if (x[next]%in%k(i + 1) /= 200*next + 3) error stop
    if (y(i)[next]%val /= 1000*next + 2) error stop
    if (y(0)[next]%in%k(3) /= 2000*next) error stop
    if (z[next]%val /= -next) error stop
    tmp = x[next]%in
    if (tmp%k(1) /= 200*next + 1) error stop
    if (i == 2 .and. x[next]%val /= next) error stop
    sync all

    ! writes change only the component that is named
    x[next]%val = 7000 + me
    x[next]%arr(2) = 8000 + me
    y(1)[next]%in%k(i) = 9000 + me
    z[next]%val = me
    sync all

    if (x%val /= 7000 + prev) error stop
    if (x%big /= 10_8 * me) error stop
    if (any(x%arr /= [100*me + 1, 8000 + prev, 100*me + 3])) error stop
    if (any(x%in%k /= [200*me + 1, 200*me + 2, 200*me + 3])) error stop
    if (y(1)%val /= 1000*me + 1) error stop
    if (any(y(1)%in%k /= [2000*me + 1, 9000 + prev, 2000*me + 1])) error stop
    if (any(y(2)%in%k /= 2000*me + 2)) error stop
    if (z%val /= prev) error stop
    if (me == 1) print *, "ok"
end program
