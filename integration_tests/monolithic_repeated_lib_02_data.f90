block data mrl02_data
    implicit none
    integer :: x, y
    common /mrl02_common/ x, y
    data x, y /1, 2/
end block data mrl02_data
