program mcmodel_02
    implicit none
    real(8) :: a(300000000)
    real(8), save :: b(100000000)
    common /mcmodel_02_blk/ a
    a(1) = 1.0d0
    a(size(a)) = 2.0d0
    b(1) = 3.0d0
    b(size(b)) = 4.0d0
    if (a(1) + a(size(a)) /= 3.0d0) error stop 'wrong common sum'
    if (b(1) + b(size(b)) /= 7.0d0) error stop 'wrong save sum'
    print *, a(1) + a(size(a)), b(1) + b(size(b))
end program mcmodel_02
