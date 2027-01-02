program coarrays_35
    implicit none

    ! Works with any number of images. Image 1 reads from image 2, or from
    ! itself when there is only one image.
    integer, allocatable :: x[:,:,:]
    integer :: src

    if (allocated(x)) error stop

    allocate(x[11:12,21:22,*])

    if (.not. allocated(x)) error stop

    if (any(lcobound(x) /= [ 11, 21, 1 ])) error stop "Wrong lcobounds"
    if (ucobound(x,1) /= 12) error stop "Wrong ucobound 1"
    if (ucobound(x,2) /= 22) error stop "Wrong ucobound 2"

    x = this_image()

    sync all

    if (this_image() == 1) then
        src = min(2, num_images())
        print *, x[10 + src,21,1]
        if (x[10 + src,21,1] /= src) error stop
    end if

    deallocate(x)
end program coarrays_35