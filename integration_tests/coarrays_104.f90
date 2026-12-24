! The default initialization of derived-type coarrays: saved and
! allocatable, scalar and array, with a nested derived-type component
program coarrays_104
    implicit none
    type :: inner
        real :: r = 2.5
    end type
    type :: t
        integer :: x = 7
        type(inner) :: in
        integer :: y(2) = [3, 4]
    end type
    type(t) :: a[*]
    type(t) :: b(3)[*]
    type(t), allocatable :: c[:], d(:)[:]
    type(t) :: remote
    integer :: i

    ! The initialization of every image is done before another image reads
    ! it: each remote read comes right after the startup or the ALLOCATE that
    ! initializes the coarray, before anything else synchronizes the images.
    remote = a[num_images()]
    if (remote%x /= 7 .or. remote%in%r /= 2.5) error stop

    if (a%x /= 7 .or. a%in%r /= 2.5 .or. any(a%y /= [3, 4])) error stop
    do i = 1, 3
        if (b(i)%x /= 7 .or. b(i)%in%r /= 2.5) error stop
    end do

    allocate(c[*])
    remote = c[mod(this_image(),num_images())+1]
    if (remote%x /= 7 .or. any(remote%y /= [3, 4])) error stop
    allocate(d(2)[*])
    if (c%x /= 7 .or. c%in%r /= 2.5 .or. any(c%y /= [3, 4])) error stop
    if (any(d%x /= 7) .or. any(d%in%r /= 2.5)) error stop
    print *, "ok"
end program
