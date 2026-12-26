subroutine coarrays_127_check()
    use coarrays_127_b, only: coarrays_127_b_check
    implicit none
    call coarrays_127_b_check()
    if (this_image() == 1) print *, "ok"
end subroutine
