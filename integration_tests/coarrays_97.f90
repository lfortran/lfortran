! Coindexed scalars in specification expressions: an array bound, a
! character length and the shape of a function result.
module coarrays_97_m
    implicit none
    integer :: n[*]
contains
    function g() result(r)
        integer :: r(n[2])
        r = 1
    end function

    subroutine c()
        character(len=n[2]) :: s
        real :: tmp(n[2], n[1])
        s = 'x'
        if (len(s) /= 4) error stop 1
        if (size(tmp, 1) /= 4 .or. size(tmp, 2) /= 2) error stop 2
    end subroutine
end module

program coarrays_97
    use coarrays_97_m
    implicit none
    n = 2*this_image()
    sync all
    if (this_image() == 1) then
        call c()
        if (size(g()) /= 4) error stop 3
        if (sum(g()) /= 4) error stop 4
    end if
    sync all
    if (this_image() == 1) print *, "ok"
end program
