program coarrays_122
    implicit none
    integer :: x[*]
    x = this_image()
    sync all
    associate (y => x)
        if (y[1] /= 1) error stop
        if (y[num_images()] /= num_images()) error stop
        associate (z => y)
            if (z[1] /= 1) error stop
        end associate
    end associate
    sync all
    print *, "ok"
end program
