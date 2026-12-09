block data mcmodel_03_bd
    implicit none
    integer(4) :: c_head, c_mid(19998), c_tail
    common /mcmodel_03_init/ c_head, c_mid, c_tail
    data c_head / 42 /
    data c_tail / 99 /
end block data mcmodel_03_bd
