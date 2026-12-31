! Separately compiled module that uses `coarrays_148_a` (whose private saved
! coarray is not visible in the `.mod` interface) and has its own
! coarray-free runtime-initialized array. Its startup constructor must run
! only its coarray-free initializer, never calling `coarrays_148_a`'s
! primary initializer (which calls `prif_init()`) before `main()`.
module coarrays_148_b
    use coarrays_148_a, only: ga, n
    implicit none
    integer :: gb(n) = 7
end module
