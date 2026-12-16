module derived_types_matmul_comp_01_m
    implicit none
    type :: t
        real :: x
        real :: y
    end type t

    type :: outer_t
        type(t) :: in
    end type outer_t

    type :: arr_comp_t
        real :: arr(2)
    end type arr_comp_t
contains
    subroutine square_inout(a, c)
        type(t), intent(in) :: a(:,:)
        type(t), intent(inout) :: c(:,:)
        c%x = matmul(a%x, a%x)
    end subroutine square_inout

    subroutine square_out(a, c)
        type(t), intent(in) :: a(:,:)
        type(t), intent(out) :: c(:,:)
        c%y = -1.0
        c%x = matmul(a%x, a%x)
    end subroutine square_out

    function square_alloc(a) result(c)
        type(t), intent(in) :: a(:,:)
        type(t), allocatable :: c(:,:)
        allocate(c(size(a, 1), size(a, 2)))
        c%y = 42.0
        c%x = matmul(a%x, a%x)
    end function square_alloc

    subroutine shift_inout(a, c)
        type(t), intent(in) :: a(:,:)
        type(t), intent(inout) :: c(:,:)
        c%x = cshift(a%x, 1, 1)
    end subroutine shift_inout

    function add_one(a) result(r)
        real, intent(in) :: a(2,2)
        real :: r(2,2)
        r = a + 1.0
    end function add_one

    subroutine assign_from_func(a, c)
        real, intent(in) :: a(2,2)
        type(t), intent(inout) :: c(:,:)
        c%x = add_one(a)
    end subroutine assign_from_func

    subroutine assign_nested(a, c)
        real, intent(in) :: a(2,2)
        type(outer_t), intent(inout) :: c(:,:)
        c%in%x = matmul(a, a)
    end subroutine assign_nested

    subroutine assign_section(a, c)
        real, intent(in) :: a(2,2)
        type(t), intent(inout) :: c(:,:)
        c(1:2, 1:2)%x = matmul(a, a)
    end subroutine assign_section

    subroutine assign_arr_comp(a, c)
        real, intent(in) :: a(2,2)
        type(arr_comp_t), intent(inout) :: c(:,:)
        c%arr(1) = matmul(a, a)
    end subroutine assign_arr_comp
end module derived_types_matmul_comp_01_m

program derived_types_matmul_comp_01
    use derived_types_matmul_comp_01_m
    implicit none
    type(t) :: a(2,2), c(2,2), c_big(3,3)
    type(t), allocatable :: c_alloc(:,:)
    type(outer_t) :: o(2,2)
    type(arr_comp_t) :: ac(2,2)
    real :: expected_mm(2,2), expected_cs(2,2), m(2,2)

    m = reshape([1.0, 2.0, 3.0, 4.0], [2,2])
    expected_mm = reshape([7.0, 10.0, 15.0, 22.0], [2,2])
    expected_cs = reshape([2.0, 1.0, 4.0, 3.0], [2,2])

    a%x = m
    a%y = 0.0

    ! 1. intent(inout) assumed-shape dummy with matmul
    c%x = 0.0
    c%y = 99.0
    call square_inout(a, c)
    if (any(c%x /= expected_mm)) error stop 1
    if (any(c%y /= 99.0)) error stop 2

    ! 2. intent(out) assumed-shape dummy with matmul
    call square_out(a, c)
    if (any(c%x /= expected_mm)) error stop 3
    if (any(c%y /= -1.0)) error stop 4

    ! 3. allocatable function result with matmul
    c_alloc = square_alloc(a)
    if (any(c_alloc%x /= expected_mm)) error stop 5
    if (any(c_alloc%y /= 42.0)) error stop 6

    ! 4. intent(inout) assumed-shape dummy with cshift
    c%x = 0.0
    c%y = 77.0
    call shift_inout(a, c)
    if (any(c%x /= expected_cs)) error stop 7
    if (any(c%y /= 77.0)) error stop 8

    ! 5. fixed-size derived-type array with matmul
    c%x = 0.0
    c%y = 55.0
    c%x = matmul(m, m)
    if (any(c%x /= expected_mm)) error stop 9
    if (any(c%y /= 55.0)) error stop 10

    ! 6. user-defined array function into assumed-shape dummy component
    c%x = 0.0
    c%y = 66.0
    call assign_from_func(m, c)
    if (any(c%x /= m + 1.0)) error stop 11
    if (any(c%y /= 66.0)) error stop 12

    ! 7. nested derived-type array component
    o%in%x = 0.0
    o%in%y = 88.0
    call assign_nested(m, o)
    if (any(o%in%x /= expected_mm)) error stop 13
    if (any(o%in%y /= 88.0)) error stop 14

    ! 8. section of assumed-shape derived-type array
    c_big%x = 0.0
    c_big%y = 33.0
    call assign_section(m, c_big)
    if (any(c_big(1:2, 1:2)%x /= expected_mm)) error stop 15
    if (any(c_big(3, :)%x /= 0.0) .or. any(c_big(:, 3)%x /= 0.0)) error stop 16
    if (any(c_big%y /= 33.0)) error stop 17

    ! 9. element of array component of derived-type array
    ac%arr(1) = 0.0
    ac%arr(2) = 123.0
    call assign_arr_comp(m, ac)
    if (any(ac%arr(1) /= expected_mm)) error stop 18
    if (any(ac%arr(2) /= 123.0)) error stop 19

    print *, "ok"
end program derived_types_matmul_comp_01
