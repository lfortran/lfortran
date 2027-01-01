module mcmodel_03_mod
    implicit none
    real(8) :: a(20000)
    integer(4) :: c_head, c_mid(19998), c_tail
    common /mcmodel_03_blk/ a
    common /mcmodel_03_init/ c_head, c_mid, c_tail
contains
    subroutine set_mcmodel_03()
        a(1) = 1.5d0
        a(20000) = 2.5d0
        c_mid(1) = 7
    end subroutine set_mcmodel_03
end module mcmodel_03_mod
