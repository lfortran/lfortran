! A class(point) array whose dynamic type extends point, passed to
! type(point) array dummies (issue #17237)
module class_array_type_dummy_01_m
    implicit none
    type :: point
        integer :: tag
    end type
    type, extends(point) :: point3
        integer :: z
    end type
    type :: base
        integer :: a, b, c
    end type
    type, extends(base) :: ext
        integer :: d
        real(8) :: e
    end type
contains
    integer function tag_sum(pts)
        type(point), intent(in) :: pts(:)
        tag_sum = sum(pts%tag)
    end function

    subroutine bump(pts)
        type(point), intent(inout) :: pts(:)
        pts%tag = pts%tag + 100
    end subroutine

    integer function tag_sum2(pts)
        type(point), intent(in) :: pts(:,:)
        tag_sum2 = sum(pts%tag)
    end function

    subroutine bump_row2(pts)
        type(point), intent(inout) :: pts(:,:)
        pts(2,:)%tag = pts(2,:)%tag + 100
    end subroutine

    integer function tag_sum_n(n, pts)
        integer, intent(in) :: n
        type(point), intent(in) :: pts(n)
        tag_sum_n = sum(pts%tag)
    end function

    subroutine bump_opt(pts)
        type(point), intent(inout), optional :: pts(:)
        if (present(pts)) pts%tag = pts%tag + 1000
    end subroutine

    subroutine pass_on(c, s)
        class(point), intent(inout) :: c(:)
        integer, intent(out) :: s
        s = tag_sum(c)
        call bump(c)
    end subroutine

    subroutine set_base(x)
        type(base), intent(out) :: x(:)
        integer :: i
        do i = 1, size(x)
            x(i) = base(i, 2*i, 3*i)
        end do
    end subroutine
end module

program class_array_type_dummy_01
    use class_array_type_dummy_01_m
    implicit none
    class(point), allocatable :: cloud(:), grid(:,:)
    class(base), allocatable :: v(:)
    integer :: i, j, s

    allocate(point3 :: cloud(4))
    cloud%tag = [1, 2, 3, 4]
    select type (cloud)
    type is (point3)
        cloud%z = -1
    end select
    if (tag_sum(cloud) /= 10) error stop 1
    call bump(cloud)
    if (any(cloud%tag /= [101, 102, 103, 104])) error stop 2
    if (tag_sum_n(4, cloud) /= 410) error stop 3
    if (tag_sum(cloud(2:3)) /= 205) error stop 4
    call bump(cloud(1:4:2))
    if (any(cloud%tag /= [201, 102, 203, 104])) error stop 5
    call pass_on(cloud, s)
    if (s /= 610) error stop 6
    if (any(cloud%tag /= [301, 202, 303, 204])) error stop 7
    call bump_opt(cloud)
    call bump_opt(cloud)
    call bump_opt()
    if (any(cloud%tag /= [2301, 2202, 2303, 2204])) error stop 8
    select type (cloud)
    type is (point3)
        if (any(cloud%z /= -1)) error stop 9
    end select

    allocate(point3 :: grid(2,3))
    do j = 1, 3
        do i = 1, 2
            grid(i,j)%tag = i + 10*j
        end do
    end do
    if (tag_sum2(grid) /= 129) error stop 10
    call bump_row2(grid)
    if (any(grid(1,:)%tag /= [11, 21, 31])) error stop 11
    if (any(grid(2,:)%tag /= [112, 122, 132])) error stop 12

    allocate(ext :: v(3))
    select type (v)
    type is (ext)
        v%d = 7
        v%e = 1.5d0
    end select
    call set_base(v)
    if (any(v%a /= [1, 2, 3])) error stop 13
    if (any(v%c /= [3, 6, 9])) error stop 14
    select type (v)
    type is (ext)
        if (any(v%d /= 7)) error stop 15
        if (any(v%e /= 1.5d0)) error stop 16
    end select
    print *, "OK"
end program
