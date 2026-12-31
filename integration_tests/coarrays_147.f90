! A large DATA array that is a saved coarray of a procedure
program coarrays_147
    implicit none
    integer :: r, left
    left = merge(num_images(), this_image() - 1, this_image() == 1)
    call neighbour(r)
    if (r /= 3) error stop 1
    sync all
    call neighbour(r)
    if (r /= 3 + left) error stop 2
contains
    subroutine neighbour(r)
        integer, intent(out) :: r
        integer, parameter :: n = 400000
        integer, save :: a(n)[*]
        data a /n*3/
        sync all
        r = a(n)[left]
        sync all
        a(n) = 3 + this_image()
    end subroutine
end program
