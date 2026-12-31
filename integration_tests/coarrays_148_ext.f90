! External subroutine that uses both modules so the main program does not.
subroutine coarrays_148_ext(r)
    use coarrays_148_a, only: ga
    use coarrays_148_b, only: gb
    implicit none
    integer, intent(out) :: r(2)
    integer, parameter :: m = 400000
    r = [ga(m), gb(m)]
    ga(m) = ga(m) + 1
    gb(m) = gb(m) + 1
end subroutine
