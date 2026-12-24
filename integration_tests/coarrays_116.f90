module coarrays_116_m
contains
    subroutine show_dummy(d)
        integer :: d[*]
        associate (y => d)
            if (y /= 42) error stop
        end associate
    end subroutine

    subroutine show_saved()
        integer, save :: s[*]
        s = 42
        associate (y => s)
            if (y /= 42) error stop
        end associate
    end subroutine
end module

program coarrays_116
    use coarrays_116_m
    implicit none
    integer :: x[*] = 42
    associate (y => x)
        if (y /= 42) error stop
    end associate
    call show_dummy(x)
    call show_saved()
    sync all
    print *, "ok"
end program
