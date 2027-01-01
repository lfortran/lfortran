! A local coarray with an initializer has the SAVE attribute implicitly
program coarrays_175
    implicit none
    integer :: me, n, next
    me = this_image()
    n = num_images()
    next = mod(me, n) + 1
    call s(.true., me, next)
    call s(.false., me, next)
    block
        integer :: b[*] = 9
        integer :: v(2)[*] = [3, 4]
        sync all
        if (b[next] /= 9) error stop 3
        if (v(2)[next] /= 4) error stop 4
        sync all
    end block
    if (me == 1) print *, "ok"
contains
    subroutine s(first, me, next)
        logical, intent(in) :: first
        integer, intent(in) :: me, next
        integer :: z[*] = 5
        sync all
        if (first) then
            if (z[next] /= 5) error stop 1
            sync all
            z = 10 + me
        else
            ! z is saved from the first call
            if (z[next] /= 10 + next) error stop 2
        end if
        sync all
    end subroutine
end program
