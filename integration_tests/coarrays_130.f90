program coarrays_130
    implicit none
    type :: t
        integer, allocatable :: c[:]
        integer, allocatable :: v(:)[:]
    end type
    type :: u
        type(t) :: tt(2)
    end type
    type(t) :: d, ta(2)
    type(u) :: ua(2)
    integer :: s(5)[*], z(20)[*], i, s5(5:9)[*]
    allocate(d%c[*])
    allocate(d%v(3)[*])
    d%c = 7 * this_image()
    d%v = this_image() * [1, 2, 3]
    allocate(ta(2)%c[*])
    allocate(ua(2)%tt(2)%v(3)[*])
    ta(2)%c = 5 * this_image()
    ua(2)%tt(2)%v = this_image() * [1, 2, 3]
    s = this_image() * [1, 2, 3, 4, 5]
    z = this_image() * [(i, i = 1, 20)]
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
    associate (a1 => z(1:19:2))
        associate (a2 => a1(2:8:2))
            associate (a3 => a2)
                associate (a4 => a3(2:3))
                    if (a4(1)[1] /= 7) error stop 12
                    if (a4(2)[num_images()] /= 11 * num_images()) error stop 13
                end associate
            end associate
        end associate
    end associate
    ! the bounds of an associate name: LBOUND of the selector, 1 for a section
    associate (w => d%v)
        if (lbound(w, 1) /= 1 .or. ubound(w, 1) /= 3) error stop 18
    end associate
    associate (r => d%v(2:3))
        if (lbound(r, 1) /= 1 .or. ubound(r, 1) /= 2) error stop 19
    end associate
    associate (w5 => s5)
        if (lbound(w5, 1) /= 5 .or. ubound(w5, 1) /= 9) error stop 20
    end associate
    associate (r5 => s5(6:8))
        if (lbound(r5, 1) /= 1 .or. ubound(r5, 1) /= 3) error stop 21
    end associate
    associate (a1 => z(1:19:2))
        associate (a2 => a1(2:8:2))
            if (lbound(a2, 1) /= 1 .or. ubound(a2, 1) /= 4) error stop 22
        end associate
    end associate
    associate (ma => ta(2)%c)
        if (ma[1] /= 5) error stop 14
        if (ma[num_images()] /= 5 * num_images()) error stop 15
    end associate
    associate (qa => ua(2)%tt(2)%v(2:3))
        if (qa(1)[1] /= 2) error stop 16
        if (qa(2)[num_images()] /= 3 * num_images()) error stop 17
    end associate
    sync all
    print *, "ok"
end program
