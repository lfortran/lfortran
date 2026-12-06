program image_index_01
    implicit none
    integer :: x[2,*]

    if (image_index(x, [1, 1]) /= 1) error stop
end program image_index_01
