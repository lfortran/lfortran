program coarrays_18
    integer :: x

    x = this_image()

    call co_broadcast(x, source_image=1)

    if (x /= 1) error stop
end program coarrays_18
