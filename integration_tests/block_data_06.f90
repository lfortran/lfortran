program block_data_06
    ! The blank between BLOCK and DATA is optional
    implicit none
    integer :: x, y, blockdata
    common /c1/ x
    common /c2/ y
    if (y /= 99) error stop 3
    ! The word is not reserved
    blockdata = 3
    y = 1 + &
        blockdata
    if (y /= 4) error stop 1
    if (x /= 42) error stop 2
end program block_data_06

BLOCKDATA bd1
    implicit none
    integer :: x
    common /c1/ x
    data x /42/
end blockdata bd1

blockdata
    implicit none
    integer :: y
    common /c2/ y
    data y /99/
end
