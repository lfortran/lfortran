! Component selection following a coindexed derived-type object (single-image)
program coarrays_148
    implicit none
    type :: inner
        integer :: pad
        real :: r
    end type
    type :: box
        integer :: x
        integer :: y(3)
        type(inner) :: in
        type(inner) :: in_arr(3)
    end type
    type(box) :: b[*]
    type(box) :: arr(2)[*]
    type(box), allocatable :: c[:]
    integer :: v, s(2), all_y(3)
    real :: rv, r_arr(3)

    b%x = 10
    b%y = [1, 2, 3]
    b%in%pad = -1
    b%in%r = 2.5
    b%in_arr(1)%pad = 101; b%in_arr(1)%r = 1.25
    b%in_arr(2)%pad = 102; b%in_arr(2)%r = 2.25
    b%in_arr(3)%pad = 103; b%in_arr(3)%r = 3.25
    arr(1)%x = 100
    arr(2)%x = 200
    arr(1)%y = [4, 5, 6]
    arr(2)%y = [7, 8, 9]
    allocate(c[*])
    c%x = 77
    c%y = [11, 12, 13]
    c%in%r = 3.5

    sync all
    v = b[1]%x
    if (v /= 10) error stop 1
    b[1]%x = 42
    if (b%x /= 42) error stop 2

    v = b[1]%y(2)
    if (v /= 2) error stop 3
    b[1]%y(2) = 22
    if (b%y(2) /= 22) error stop 4

    s = b[1]%y(2:3)
    if (any(s /= [22, 3])) error stop 5

    all_y = b[1]%y
    if (any(all_y /= [1, 22, 3])) error stop 7
    b[1]%y = [5, 6, 7]
    if (any(b%y /= [5, 6, 7])) error stop 8

    rv = b[1]%in%r
    if (abs(rv - 2.5) > 1e-6) error stop 9
    b[1]%in%r = 9.5
    if (abs(b%in%r - 9.5) > 1e-6) error stop 10

    r_arr = b[1]%in_arr%r
    if (any(abs(r_arr - [1.25, 2.25, 3.25]) > 1e-6)) error stop 21
    b[1]%in_arr%r = [4.5, 5.5, 6.5]
    if (any(abs(b%in_arr%r - [4.5, 5.5, 6.5]) > 1e-6)) error stop 22
    if (any(b%in_arr%pad /= [101, 102, 103])) error stop 23

    v = arr(2)[1]%x
    if (v /= 200) error stop 11
    arr(2)[1]%x = 250
    if (arr(2)%x /= 250) error stop 12

    v = arr(2)[1]%y(3)
    if (v /= 9) error stop 13
    arr(2)[1]%y(3) = 99
    if (arr(2)%y(3) /= 99) error stop 14

    s = arr(1:2)[1]%x
    if (any(s /= [100, 250])) error stop 15
    arr(1:2)[1]%x = [111, 222]
    if (arr(1)%x /= 111 .or. arr(2)%x /= 222) error stop 16

    v = c[1]%x
    if (v /= 77) error stop 17
    c[1]%x = 88
    if (c%x /= 88) error stop 18
    if (c[1]%y(1) /= 11) error stop 19
    c[1]%y(1) = 111
    if (c%y(1) /= 111) error stop 20

    print *, "ok"
end program
