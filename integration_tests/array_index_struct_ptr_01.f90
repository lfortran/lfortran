program array_index_struct_ptr_01
    implicit none
    type :: region_t
        integer, pointer :: idx => null()
        integer, dimension(:), pointer :: arr => null()
        integer, dimension(:,:), pointer :: mat => null()
    end type

    type(region_t) :: r
    integer, target :: idx_val
    integer, dimension(4), target :: arr_data
    integer, dimension(2, 3), target :: mat_data

    idx_val = 3
    arr_data = [10, 20, 30, 40]
    mat_data = reshape([1, 2, 3, 4, 5, 6], [2, 3])

    r%idx => idx_val
    r%arr => arr_data
    r%mat => mat_data

    if (r%arr(r%idx) /= 30) error stop 1
    if (r%mat(2, r%idx) /= 6) error stop 2

    r%arr(r%idx) = 99
    if (arr_data(3) /= 99) error stop 3

    print *, "ok"
end program
