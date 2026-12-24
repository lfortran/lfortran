program coarrays_126
    implicit none
    type :: t
        integer, allocatable :: c[:]
    end type
    integer :: a(0:2)[*], s(5)[*], m(0:1, 2:3)[*]
    integer, allocatable :: c(:)[:]
    type(t) :: d
    integer :: i, j
    a = this_image() * [10, 20, 30]
    s = this_image() * [1, 2, 3, 4, 5]
    do j = 2, 3
        do i = 0, 1
            m(i, j) = this_image() * (10 * i + j)
        end do
    end do
    allocate(c(5:7)[*])
    c = this_image() * [1, 2, 3]
    allocate(d%c[*])
    d%c = 7 * this_image()
    sync all
    ! the associate name of a whole coarray has the lower bounds of the coarray
    associate (b => a)
        if (b(0)[1] /= 10) error stop 1
        if (b(2)[num_images()] /= 30 * num_images()) error stop 2
        if (any(b(1:2)[1] /= [20, 30])) error stop 3
        associate (q => b)
            if (q(1)[1] /= 20) error stop 4
        end associate
    end associate
    associate (z => m)
        if (z(1, 2)[1] /= 12) error stop 5
        if (z(0, 3)[num_images()] /= 3 * num_images()) error stop 6
    end associate
    associate (e => c)
        if (e(5)[1] /= 1) error stop 7
        if (e(7)[num_images()] /= 3 * num_images()) error stop 8
    end associate
    ! the associate name of a section starts at 1
    associate (r => s(2:4))
        if (r(1)[1] /= 2) error stop 9
        if (r(3)[num_images()] /= 4 * num_images()) error stop 10
    end associate
    associate (u => s(1:5:2))
        if (u(2)[1] /= 3) error stop 11
        if (u(3)[num_images()] /= 5 * num_images()) error stop 12
    end associate
    ! the selector is a derived type with a coarray component
    associate (n => d)
        if (n%c[1] /= 7) error stop 13
    end associate
    associate (r => s(:))
        if (r(2)[1] /= 2) error stop 14
    end associate
    sync all
    print *, "ok"
end program
