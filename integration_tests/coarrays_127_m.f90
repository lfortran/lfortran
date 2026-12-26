module coarrays_127_a
    implicit none
    integer, target, save :: co_a[*] = 5
end module coarrays_127_a

module coarrays_127_b
    use coarrays_127_a, only: co_a
    implicit none
    integer, save :: co_b[*] = 6
    integer, pointer :: p => co_a
contains
    subroutine coarrays_127_b_check()
        integer, save :: hidden[*] = 7
        if (.not. associated(p)) error stop 1
        if (p /= 5) error stop 2
        if (co_b /= 6) error stop 3
        if (hidden /= 7) error stop 4
        hidden = 10 + this_image()
        sync all
        if (hidden[num_images()] /= 10 + num_images()) error stop 5
        co_a = 20 + this_image()
        sync all
        if (p /= 20 + this_image()) error stop 6
        if (co_a[1] /= 21) error stop 7
    end subroutine
end module coarrays_127_b
