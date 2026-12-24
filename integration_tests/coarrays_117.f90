program coarrays_117
    ! An initialized coarray of the main program holds its initial value
    ! before the images first synchronize, so a put another image makes
    ! right after that is not overwritten by the initialization (#21193).
    implicit none
    integer, parameter :: n = 8
    integer :: b(n)[*] = -1
    integer :: me, np, j, k
    me = this_image()
    np = num_images()
    if (me <= n) then
        do j = 1, np
            if (j /= me) b(me)[j] = me
        end do
        b(me) = me
    end if
    sync all
    do k = 1, n
        if (k <= np) then
            if (b(k) /= k) error stop
        else
            if (b(k) /= -1) error stop
        end if
    end do
end program coarrays_117
