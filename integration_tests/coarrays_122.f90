program coarrays_122
    implicit none
    integer :: x[*]
    integer :: a(3)[*]
    x = this_image()
    a = this_image() * [1, 2, 3]
    sync all
    associate (y => x)
        if (y[1] /= 1) error stop
        if (y[num_images()] /= num_images()) error stop
        associate (z => y)
            if (z[1] /= 1) error stop
        end associate
    end associate
    associate (b => a)
        if (b(2)[1] /= 2) error stop
        if (b(3)[num_images()] /= 3 * num_images()) error stop
    end associate
    sync all
    print *, "ok"
end program
