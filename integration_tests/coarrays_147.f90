! Components of coindexed objects of derived type (#12262)
program coarrays_147
    implicit none
    type :: inner
        integer :: k(3)
    end type
    type :: t
        integer :: val
        integer :: arr(3)
        type(inner) :: in
    end type
    type(t) :: x[*]
    type(t) :: y(2)[*]
    integer :: me

    me = this_image()
    x%val = me
    x%arr = [1, 2, 3]
    x%in%k = [4, 5, 6]
    y(1)%val = 10
    y(2)%val = 20
    y(2)%in%k = [7, 8, 9]
    sync all

    if (x[1]%val /= 1) error stop
    if (x[1]%arr(2) /= 2) error stop
    if (x[1]%in%k(3) /= 6) error stop
    if (y(2)[1]%val /= 20) error stop
    if (y(2)[1]%in%k(1) /= 7) error stop
    sync all

    if (me == 1) then
        x[1]%val = 42
        x[1]%arr(3) = 30
        y(1)[1]%in%k(2) = 50
    end if
    sync all

    if (x[1]%val /= 42) error stop
    if (x[1]%arr(3) /= 30) error stop
    if (y(1)[1]%in%k(2) /= 50) error stop
end program
