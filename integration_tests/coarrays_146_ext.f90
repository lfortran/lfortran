! The only user of the modules. It has no data of its own to initialize at
! startup, so only the object file of the modules can initialize theirs.
subroutine coarrays_146_ext(r)
    use coarrays_146_a, only: ga
    use coarrays_146_b, only: gb, gc
    implicit none
    integer, intent(out) :: r(4)
    integer, parameter :: m = 400000
    r = [ga(m), gb(7), gb(8), gc(m)]
    ga(m) = ga(m) + 1
end subroutine
