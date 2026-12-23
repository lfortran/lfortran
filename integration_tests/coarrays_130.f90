program coarrays_130
    implicit none
    type :: t
        integer, allocatable :: c[:]
        integer, allocatable :: v(:)[:]
    end type
    type(t) :: d
    allocate(d%c[*])
    allocate(d%v(3)[*])
    d%c = 7 * this_image()
    d%v = this_image() * [1, 2, 3]
    sync all
    associate (n => d%c)
        if (n[1] /= 7) error stop 1
        if (n[num_images()] /= 7 * num_images()) error stop 2
        associate (m => n)
            if (m[1] /= 7) error stop 3
        end associate
    end associate
    associate (w => d%v)
        if (w(1)[1] /= 1) error stop 4
        if (w(3)[num_images()] /= 3 * num_images()) error stop 5
        if (any(w(2:3)[1] /= [2, 3])) error stop 6
    end associate
    sync all
    print *, "ok"
end program
