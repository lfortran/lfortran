program mcmodel_01
    implicit none
    real(8) :: a(2)
    real(8), save :: b(2)
    common /mcmodel_01_blk/ a
    a(1) = 1.0d0
    a(2) = 2.0d0
    b(1) = 3.0d0
    b(2) = 4.0d0
    if (a(1) + a(2) /= 3.0d0) error stop
    if (b(1) + b(2) /= 7.0d0) error stop
    print *, a(1) + a(2), b(1) + b(2)
end program mcmodel_01
