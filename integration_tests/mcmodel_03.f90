program mcmodel_03
    use mcmodel_03_mod, only: set_mcmodel_03
    implicit none
    real(8) :: a(20000)
    integer(4) :: c_head, c_mid(19998), c_tail
    common /mcmodel_03_blk/ a
    common /mcmodel_03_init/ c_head, c_mid, c_tail
    call set_mcmodel_03()
    if (a(1) /= 1.5d0) error stop 'wrong a(1)'
    if (a(20000) /= 2.5d0) error stop 'wrong a(20000)'
    if (c_head /= 42) error stop 'wrong c_head'
    if (c_mid(1) /= 7) error stop 'wrong c_mid(1)'
    if (c_tail /= 99) error stop 'wrong c_tail'
    print *, a(1), a(20000), c_head, c_mid(1), c_tail
end program mcmodel_03
