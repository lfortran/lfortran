program optional_25
    implicit none

    real :: a(4) = [1.0, 5.0, 3.0, 2.0]
    real :: dup(4) = [2.0, 5.0, 5.0, 2.0]
    logical :: m(4) = [.true., .false., .true., .true.]
    logical :: m2(4) = [.false., .true., .true., .true.]
    logical :: strided(7) = [.true., .false., .false., .false., .true., .false., .true.]
    real :: empty(0)
    logical :: empty_m(0)

    real :: mat(2, 3)
    logical :: mm(2, 3)
    real :: res2(2), res3(3)
    integer :: loc2(2), loc3(3)

    integer :: ia(4) = [1, 2, 4, 8]
    integer :: ib(4) = [7, 3, 5, 1]

    mat = reshape([1.0, 4.0, 2.0, 5.0, 3.0, 6.0], [2, 3])
    mm = reshape([.true., .false., .false., .true., .true., .true.], [2, 3])

    ! 1D sum, product, minval, maxval with array optional mask
    if (abs(my_sum(a) - 11.0) > 1e-6) error stop 1
    if (abs(my_sum(a, m) - 6.0) > 1e-6) error stop 2
    if (abs(my_sum(a, strided(1:7:2)) - 6.0) > 1e-6) error stop 3
    if (abs(my_sum_expr(a) - 15.0) > 1e-6) error stop 4
    if (abs(my_sum_expr(a, m) - 9.0) > 1e-6) error stop 5

    if (abs(my_prod(a) - 30.0) > 1e-6) error stop 6
    if (abs(my_prod(a, m) - 6.0) > 1e-6) error stop 7

    if (abs(my_maxval(a) - 5.0) > 1e-6) error stop 8
    if (abs(my_maxval(a, m) - 3.0) > 1e-6) error stop 9

    if (abs(my_minval(a) - 1.0) > 1e-6) error stop 10
    if (abs(my_minval(a, m2) - 2.0) > 1e-6) error stop 11

    ! 1D maxloc, minloc, findloc with array optional mask (with and without dim)
    if (my_maxloc_dim(a) /= 2) error stop 12
    if (my_maxloc_dim(a, m) /= 3) error stop 13
    if (any(my_maxloc_nodim(a) /= [2])) error stop 14
    if (any(my_maxloc_nodim(a, m) /= [3])) error stop 15

    if (my_minloc_dim(a) /= 1) error stop 16
    if (my_minloc_dim(a, m2) /= 4) error stop 17
    if (any(my_minloc_nodim(a) /= [1])) error stop 18
    if (any(my_minloc_nodim(a, m2) /= [4])) error stop 19

    if (my_findloc_dim(a, 5.0) /= 2) error stop 20
    if (my_findloc_dim(a, 5.0, m) /= 0) error stop 21
    if (my_findloc_dim(a, 3.0, m) /= 3) error stop 22

    ! Optional back argument in maxloc, minloc, findloc
    if (my_maxloc_back(dup) /= 2) error stop 25
    if (my_maxloc_back(dup, back=.true.) /= 3) error stop 26
    if (my_maxloc_back(dup, back=.false.) /= 2) error stop 27
    if (my_minloc_back(dup) /= 1) error stop 28
    if (my_minloc_back(dup, back=.true.) /= 4) error stop 29

    ! Bitwise reductions iany, iall, iparity with optional array mask
    if (my_iany(ia) /= 15) error stop 32
    if (my_iany(ia, m) /= 13) error stop 33
    if (my_iall(ib) /= 1) error stop 34
    if (my_iall(ib, [.true., .true., .false., .false.]) /= 3) error stop 35
    if (my_iparity(ia) /= 15) error stop 36
    if (my_iparity(ia, m) /= 13) error stop 37

    ! Scalar optional mask
    if (abs(my_sum_scalar(a) - 11.0) > 1e-6) error stop 38
    if (abs(my_sum_scalar(a, .true.) - 11.0) > 1e-6) error stop 39
    if (abs(my_sum_scalar(a, .false.) - 0.0) > 1e-6) error stop 40
    if (abs(my_prod_scalar(a) - 30.0) > 1e-6) error stop 41
    if (abs(my_prod_scalar(a, .false.) - 1.0) > 1e-6) error stop 42
    if (abs(my_maxval_scalar(a) - 5.0) > 1e-6) error stop 43
    if (abs(my_minval_scalar(a) - 1.0) > 1e-6) error stop 44
    if (my_maxloc_scalar(a) /= 2) error stop 45
    if (my_maxloc_scalar(a, .false.) /= 0) error stop 46
    if (my_minloc_scalar(a) /= 1) error stop 47
    if (my_minloc_scalar(a, .false.) /= 0) error stop 48
    if (my_findloc_scalar(a, 3.0) /= 3) error stop 49
    if (my_findloc_scalar(a, 3.0, .false.) /= 0) error stop 50

    ! Rank-2 arrays with dim= and optional array mask
    res3 = my_sum_2d_dim(mat, 1)
    if (any(abs(res3 - [5.0, 7.0, 9.0]) > 1e-6)) error stop 51
    res3 = my_sum_2d_dim(mat, 1, mm)
    if (any(abs(res3 - [1.0, 5.0, 9.0]) > 1e-6)) error stop 52

    res2 = my_prod_2d_dim(mat, 2)
    if (any(abs(res2 - [6.0, 120.0]) > 1e-6)) error stop 53
    res2 = my_prod_2d_dim(mat, 2, mm)
    if (any(abs(res2 - [3.0, 30.0]) > 1e-6)) error stop 54

    res3 = my_maxval_2d_dim(mat, 1)
    if (any(abs(res3 - [4.0, 5.0, 6.0]) > 1e-6)) error stop 55
    res3 = my_maxval_2d_dim(mat, 1, mm)
    if (any(abs(res3 - [1.0, 5.0, 6.0]) > 1e-6)) error stop 56

    res3 = my_minval_2d_dim(mat, 1)
    if (any(abs(res3 - [1.0, 2.0, 3.0]) > 1e-6)) error stop 57
    res3 = my_minval_2d_dim(mat, 1, mm)
    if (any(abs(res3 - [1.0, 5.0, 3.0]) > 1e-6)) error stop 58

    loc3 = my_maxloc_2d_dim(mat, 1)
    if (any(loc3 /= [2, 2, 2])) error stop 59
    loc3 = my_maxloc_2d_dim(mat, 1, mm)
    if (any(loc3 /= [1, 2, 2])) error stop 60

    loc2 = my_maxloc_2d_nodim(mat)
    if (any(loc2 /= [2, 3])) error stop 61
    loc2 = my_minloc_2d_nodim(mat, mm)
    if (any(loc2 /= [1, 1])) error stop 62

    ! Zero-sized arrays (present and absent mask)
    if (abs(my_sum(empty) - 0.0) > 1e-6) error stop 65
    if (abs(my_sum(empty, empty_m) - 0.0) > 1e-6) error stop 66
    if (abs(my_prod(empty) - 1.0) > 1e-6) error stop 67
    if (abs(my_prod(empty, empty_m) - 1.0) > 1e-6) error stop 68
    if (my_maxloc_dim(empty) /= 0) error stop 69
    if (my_maxloc_dim(empty, empty_m) /= 0) error stop 70
    if (my_minloc_dim(empty) /= 0) error stop 71
    if (my_findloc_dim(empty, 1.0) /= 0) error stop 72

    print *, "ok"

contains

    real function my_sum(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_sum = sum(x, mask)
    end function

    real function my_sum_expr(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_sum_expr = sum(x + 1.0, mask=mask)
    end function

    real function my_prod(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_prod = product(x, mask)
    end function

    real function my_maxval(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_maxval = maxval(x, mask)
    end function

    real function my_minval(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_minval = minval(x, mask)
    end function

    integer function my_maxloc_dim(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_maxloc_dim = maxloc(x, dim=1, mask=mask)
    end function

    function my_maxloc_nodim(x, mask) result(res)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        integer :: res(1)
        res = maxloc(x, mask=mask)
    end function

    integer function my_minloc_dim(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_minloc_dim = minloc(x, dim=1, mask=mask)
    end function

    function my_minloc_nodim(x, mask) result(res)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        integer :: res(1)
        res = minloc(x, mask=mask)
    end function

    integer function my_findloc_dim(x, val, mask)
        real, intent(in) :: x(:), val
        logical, intent(in), optional :: mask(:)
        my_findloc_dim = findloc(x, val, dim=1, mask=mask)
    end function

    integer function my_maxloc_back(x, mask, back)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        logical, intent(in), optional :: back
        my_maxloc_back = maxloc(x, dim=1, mask=mask, back=back)
    end function

    integer function my_minloc_back(x, mask, back)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        logical, intent(in), optional :: back
        my_minloc_back = minloc(x, dim=1, mask=mask, back=back)
    end function

    integer function my_iany(x, mask)
        integer, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_iany = iany(x, mask=mask)
    end function

    integer function my_iall(x, mask)
        integer, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_iall = iall(x, mask=mask)
    end function

    integer function my_iparity(x, mask)
        integer, intent(in) :: x(:)
        logical, intent(in), optional :: mask(:)
        my_iparity = iparity(x, mask=mask)
    end function

    real function my_sum_scalar(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask
        my_sum_scalar = sum(x, mask=mask)
    end function

    real function my_prod_scalar(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask
        my_prod_scalar = product(x, mask=mask)
    end function

    real function my_maxval_scalar(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask
        my_maxval_scalar = maxval(x, mask=mask)
    end function

    real function my_minval_scalar(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask
        my_minval_scalar = minval(x, mask=mask)
    end function

    integer function my_maxloc_scalar(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask
        my_maxloc_scalar = maxloc(x, dim=1, mask=mask)
    end function

    integer function my_minloc_scalar(x, mask)
        real, intent(in) :: x(:)
        logical, intent(in), optional :: mask
        my_minloc_scalar = minloc(x, dim=1, mask=mask)
    end function

    integer function my_findloc_scalar(x, val, mask)
        real, intent(in) :: x(:), val
        logical, intent(in), optional :: mask
        my_findloc_scalar = findloc(x, val, dim=1, mask=mask)
    end function

    function my_sum_2d_dim(x, d, mask) result(res)
        real, intent(in) :: x(:, :)
        integer, intent(in) :: d
        logical, intent(in), optional :: mask(:, :)
        real :: res(size(x, 3 - d))
        res = sum(x, dim=d, mask=mask)
    end function

    function my_prod_2d_dim(x, d, mask) result(res)
        real, intent(in) :: x(:, :)
        integer, intent(in) :: d
        logical, intent(in), optional :: mask(:, :)
        real :: res(size(x, 3 - d))
        res = product(x, dim=d, mask=mask)
    end function

    function my_maxval_2d_dim(x, d, mask) result(res)
        real, intent(in) :: x(:, :)
        integer, intent(in) :: d
        logical, intent(in), optional :: mask(:, :)
        real :: res(size(x, 3 - d))
        res = maxval(x, dim=d, mask=mask)
    end function

    function my_minval_2d_dim(x, d, mask) result(res)
        real, intent(in) :: x(:, :)
        integer, intent(in) :: d
        logical, intent(in), optional :: mask(:, :)
        real :: res(size(x, 3 - d))
        res = minval(x, dim=d, mask=mask)
    end function

    function my_maxloc_2d_dim(x, d, mask) result(res)
        real, intent(in) :: x(:, :)
        integer, intent(in) :: d
        logical, intent(in), optional :: mask(:, :)
        integer :: res(size(x, 3 - d))
        res = maxloc(x, dim=d, mask=mask)
    end function

    function my_maxloc_2d_nodim(x, mask) result(res)
        real, intent(in) :: x(:, :)
        logical, intent(in), optional :: mask(:, :)
        integer :: res(2)
        res = maxloc(x, mask=mask)
    end function

    function my_minloc_2d_nodim(x, mask) result(res)
        real, intent(in) :: x(:, :)
        logical, intent(in), optional :: mask(:, :)
        integer :: res(2)
        res = minloc(x, mask=mask)
    end function

end program
