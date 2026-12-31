! Component selection following a coindexed derived-type object (multi-image)
program coarrays_149
    implicit none
    type :: inner
        real :: r
    end type
    type :: box
        integer :: x
        integer :: y(3)
        type(inner) :: in
    end type
    type(box), save :: b[*]
    type(box), save :: arr(2)[*]
    type(box), allocatable :: c[:]
    integer :: me, n, next, prev, v, s(2), all_y(3)
    real :: rv

    me = this_image()
    n = num_images()
    next = mod(me, n) + 1
    prev = mod(me - 2 + n, n) + 1

    b%x = 10 * me
    b%y = [10 * me + 1, 10 * me + 2, 10 * me + 3]
    b%in%r = real(me) + 0.5
    arr(1)%x = 100 * me + 1
    arr(2)%x = 100 * me + 2
    arr(1)%y = [me, me + 1, me + 2]
    arr(2)%y = [me + 3, me + 4, me + 5]
    allocate(c[*])
    c%x = 50 * me
    c%y = [50 * me + 1, 50 * me + 2, 50 * me + 3]
    c%in%r = real(me) + 0.25

    sync all
    ! Remote reads from image `next`
    v = b[next]%x
    if (v /= 10 * next) error stop 1
    v = b[next]%y(2)
    if (v /= 10 * next + 2) error stop 2
    s = b[next]%y(2:3)
    if (any(s /= [10 * next + 2, 10 * next + 3])) error stop 3
    all_y = b[next]%y
    if (any(all_y /= [10 * next + 1, 10 * next + 2, 10 * next + 3])) error stop 4
    rv = b[next]%in%r
    if (abs(rv - (real(next) + 0.5)) > 1e-6) error stop 5
    v = arr(2)[next]%x
    if (v /= 100 * next + 2) error stop 6
    v = arr(2)[next]%y(3)
    if (v /= next + 5) error stop 7
    s = arr(1:2)[next]%x
    if (any(s /= [100 * next + 1, 100 * next + 2])) error stop 8
    v = c[next]%x
    if (v /= 50 * next) error stop 9
    if (c[next]%y(1) /= 50 * next + 1) error stop 10

    sync all
    ! Remote writes to image `next`
    b[next]%x = 700 + me
    b[next]%y(2:3) = [800 + me, 900 + me]
    b[next]%in%r = real(me) + 10.5
    arr(2)[next]%x = 300 + me
    arr(2)[next]%y(3) = 400 + me
    c[next]%x = 600 + me

    sync all
    ! Verify values written by image `prev`
    if (b%x /= 700 + prev) error stop 11
    if (b%y(1) /= 10 * me + 1 .or. b%y(2) /= 800 + prev .or. b%y(3) /= 900 + prev) error stop 12
    if (abs(b%in%r - (real(prev) + 10.5)) > 1e-6) error stop 13
    if (arr(2)%x /= 300 + prev) error stop 14
    if (arr(2)%y(3) /= 400 + prev) error stop 15
    if (c%x /= 600 + prev) error stop 16

    sync all
    if (me == 1) print *, "ok"
end program
