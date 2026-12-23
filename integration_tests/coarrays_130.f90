program coarrays_130
    implicit none
    type :: t
        integer, allocatable :: c[:]
        integer, allocatable :: v(:)[:]
    end type
    type(t) :: d
    integer :: s(5)[*]
    allocate(d%c[*])
    allocate(d%v(3)[*])
    d%c = 7 * this_image()
    d%v = this_image() * [1, 2, 3]
    s = this_image() * [1, 2, 3, 4, 5]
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
    associate (r => d%v(2:3))
        if (r(1)[1] /= 2) error stop 7
        if (r(2)[num_images()] /= 3 * num_images()) error stop 8
    end associate
    associate (a => s(1:5:2))
        associate (b => a(2:3))
            if (b(1)[1] /= 3) error stop 9
            if (b(2)[num_images()] /= 5 * num_images()) error stop 10
        end associate
        associate (c => a)
            if (c(2)[1] /= 3) error stop 11
        end associate
    end associate
    sync all
    print *, "ok"
end program
