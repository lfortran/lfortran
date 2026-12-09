module equivalence_52_mod
    implicit none
    real(8) :: ka(2, 3), absa(6)
    equivalence (ka(1, 1), absa(1))

    real(8) :: kb(5, 13:59, 2), absb(235, 2)
    equivalence (kb(1, 13, 1), absb(1, 1))

    real(8) :: kc(5, 13:15), absc(10)
    equivalence (kc(1, 14), absc(1))
end module
