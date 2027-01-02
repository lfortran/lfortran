module coarrays_06_m
    integer :: x[*]
contains
    subroutine show()
        print *, x[num_images()]
    end subroutine
end module coarrays_06_m

program coarrays_06
    use coarrays_06_m
    call show()
    sync all
end program coarrays_06
