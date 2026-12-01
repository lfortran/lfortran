! Chains of whole arrays in a module keep working (#17261)
module equivalence_53_m
    implicit none
    integer :: w1(3), w2(3), w3(3)
    integer :: v1(3), v2(4), v3(5)
    equivalence (w1, w2), (w2, w3)
    equivalence (v1, v2), (v2, v3)
end module

program equivalence_53
    use equivalence_53_m
    implicit none
    integer :: i
    w3 = [1, 2, 3]
    if (w1(2) /= 2 .or. w2(3) /= 3) error stop 1
    w1(1) = 10
    if (w3(1) /= 10) error stop 2
    v3 = [(i, i = 1, 5)]
    if (v1(2) /= 2 .or. v2(4) /= 4) error stop 3
    print *, "OK"
end program
