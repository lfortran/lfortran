program optional_26
    implicit none

    real :: a(4) = [1.0, 5.0, 3.0, 2.0]
    real :: dup(4) = [2.0, 5.0, 5.0, 2.0]
    logical :: m(4) = [.true., .false., .true., .true.]
    real :: mat(2, 3)
    logical :: mm(2, 3)
    real :: res3(3)
    integer :: imat(2, 3)
    integer :: loc3(3)
    logical, allocatable :: alloc_m(:)
    logical, target :: tgt_m(4) = [.true., .false., .true., .false.]
    logical, pointer :: ptr_m(:) => null()

    mat = reshape([1.0, 4.0, 2.0, 5.0, 3.0, 6.0], [2, 3])
    mm = reshape([.true., .false., .false., .true., .true., .true.], [2, 3])
    imat = reshape([1, 2, 4, 8, 16, 32], [2, 3])

    if (any(my_findloc_nodim(a, 5.0) /= [2])) error stop 1
    if (any(my_findloc_nodim(a, 5.0, m) /= [0])) error stop 2
    if (any(my_findloc_nodim(a, 3.0, m) /= [3])) error stop 3
    if (my_findloc_back(dup, 5.0) /= 2) error stop 8
    if (my_findloc_back(dup, 5.0, back=.true.) /= 3) error stop 9

    if (abs(my_reduce(a) - 11.0) > 1e-6) error stop 4
    if (abs(my_reduce(a, m) - 6.0) > 1e-6) error stop 5

    res3 = my_reduce_2d_dim(mat, 1)
    if (any(abs(res3 - [5.0, 7.0, 9.0]) > 1e-6)) error stop 6
    res3 = my_reduce_2d_dim(mat, 1, mm)
    if (any(abs(res3 - [1.0, 5.0, 9.0]) > 1e-6)) error stop 7

    loc3 = my_findloc_2d_dim(imat, 8, 1)
    if (any(loc3 /= [0, 2, 0])) error stop 10
    loc3 = my_findloc_2d_dim(imat, 4, 1, mm)
    if (any(loc3 /= [0, 0, 0])) error stop 11

    ! Unallocated allocatable and disassociated pointer array mask (F2018 15.5.2.12)
    if (abs(sum(a, mask=alloc_m) - 11.0) > 1e-6) error stop 12
    if (abs(maxval(a, mask=alloc_m) - 5.0) > 1e-6) error stop 13
    if (maxloc(a, dim=1, mask=alloc_m) /= 2) error stop 14
    if (findloc(a, 5.0, dim=1, mask=alloc_m) /= 2) error stop 15

    allocate(alloc_m(4))
    alloc_m = m
    if (abs(sum(a, mask=alloc_m) - 6.0) > 1e-6) error stop 16
    if (abs(maxval(a, mask=alloc_m) - 3.0) > 1e-6) error stop 17
    if (maxloc(a, dim=1, mask=alloc_m) /= 3) error stop 18
    if (findloc(a, 5.0, dim=1, mask=alloc_m) /= 0) error stop 19
    deallocate(alloc_m)

    if (abs(sum(a, mask=ptr_m) - 11.0) > 1e-6) error stop 20
    if (abs(product(a, mask=ptr_m) - 30.0) > 1e-6) error stop 21
    if (minloc(a, dim=1, mask=ptr_m) /= 1) error stop 22
    ptr_m => tgt_m
    if (abs(sum(a, mask=ptr_m) - 4.0) > 1e-6) error stop 23
    if (abs(product(a, mask=ptr_m) - 3.0) > 1e-6) error stop 24

    ! Optional allocatable array dummy mask
    if (abs(my_sum_opt_alloc(a) - 11.0) > 1e-6) error stop 25
    if (abs(my_sum_opt_alloc(a, alloc_m) - 11.0) > 1e-6) error stop 26
    allocate(alloc_m(4))
    alloc_m = m
    if (abs(my_sum_opt_alloc(a, alloc_m) - 6.0) > 1e-6) error stop 27

    print *, "ok"

contains

    pure real function add_real(x, y)
        real, intent(in) :: x, y
        add_real = x + y
    end function

    function my_findloc_nodim(x, val, mask) result(res)
        real, intent(in) :: x(:), val
        logical, intent(in), optional :: mask(:)
        integer :: res(1)
        res = findloc(x, val, mask=mask)
    end function

    integer function my_findloc_back(x, val, mask, back)
        real, intent(in) :: x(:), val
        logical, intent(in), optional :: mask(:)
        logical, intent(in), optional :: back
        my_findloc_back = findloc(x, val, dim=1, mask=mask, back=back)
    end function

    real function my_reduce(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_reduce = reduce(x, add_real, mask)
    end function

    function my_reduce_2d_dim(x, d, mask) result(res)
        real, intent(in) :: x(:, :)
        integer, intent(in) :: d
        logical, intent(in), optional :: mask(:, :)
        real :: res(size(x, 3 - d))
        res = reduce(x, add_real, dim=d, mask=mask)
    end function

    function my_findloc_2d_dim(x, val, d, mask) result(res)
        integer, intent(in) :: x(:, :), val, d
        logical, intent(in), optional :: mask(:, :)
        integer :: res(size(x, 3 - d))
        res = findloc(x, val, dim=d, mask=mask)
    end function

    real function my_sum_opt_alloc(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), allocatable, optional :: mask(:)
        my_sum_opt_alloc = sum(x, mask=mask)
    end function

end program
