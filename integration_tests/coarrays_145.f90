! A coindexed reference to a saved coarray declared in a BLOCK (issue #22235)
module coarrays_145_m
contains
    subroutine check()
        block
            integer, save :: z[*] = 7
            if (z[1] /= 7) error stop 5
        end block
    end subroutine

    subroutine check2()
        block
            integer, save :: z[*] = 8
            if (z[1] /= 8) error stop 6
        end block
    end subroutine
end module

program coarrays_145
    use coarrays_145_m
    implicit none
    block
        integer, save :: x[*] = 5
        integer, save :: y(3)[*] = [1, 2, 3]
        if (x[1] /= 5) error stop 1
        if (y(2)[num_images()] /= 2) error stop 2
        sync all
        x = 10 * this_image()
        sync all
        if (x[num_images()] /= 10 * num_images()) error stop 3
    end block
    call check()
    call check2()
    block
        integer, save :: x[*] = 9
        if (x[1] /= 9) error stop 7
    end block
    if (this_image() == 1) print *, "ok"
end program
