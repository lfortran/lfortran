! External subroutine that uses both modules so the main program uses neither.
subroutine coarrays_148_ext(r)
    use coarrays_148_a, only: ga, bump_ca
    use coarrays_148_b, only: gb, bump_local
    implicit none
    integer, intent(out) :: r(4)
    integer, parameter :: m = 400000
    r = [ga(m), gb(m), bump_ca(), bump_local()]
    ga(m) = ga(m) + 1
    gb(m) = gb(m) + 1
end subroutine
