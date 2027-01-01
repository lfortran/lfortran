! The only user of the modules. It has no data of its own to initialize at
! startup, so only the object file of the modules can initialize theirs.
subroutine coarrays_146_ext(r)
    use coarrays_146_a, only: ca, pa, ga, gd
    use coarrays_146_b, only: gb, gc
    implicit none
    integer, intent(out) :: r(7)
    integer, parameter :: m = 400000
    if (.not. associated(pa, ca)) error stop 10
    r = [ca, pa, ga(m), gd(m), gb(7), gb(8), gc(m)]
    ca = 10 * this_image() + ga(m)
    sync all
    if (ca[1] /= 10 + ga(m)) error stop 11
    sync all
    ga(m) = ga(m) + 1
    gd(m) = gd(m) + 1
end subroutine
