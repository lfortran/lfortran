! The only user of the modules, with a large DATA array of its own.
subroutine coarrays_146_ext(r)
    use coarrays_146_a, only: ga
    use coarrays_146_b, only: gb, gc
    implicit none
    integer, intent(out) :: r(5)
    integer, parameter :: m = 400000
    integer :: a(m)
    data a /m*6/
    r = [ga(m), gb(7), gb(8), gc(m), a(m)]
    ga(m) = ga(m) + 1
end subroutine
