! A present optional class(point) array dummy passed on to an optional
! type(point) array dummy (issue #17237). Labelled llvm-only: gfortran 15
! segfaults on this pattern.
module class_array_type_dummy_02_m
    implicit none
    type :: point
        integer :: tag
    end type
    type, extends(point) :: point3
        integer :: z
    end type
contains
    subroutine bump_opt(pts)
        type(point), intent(inout), optional :: pts(:)
        if (present(pts)) pts%tag = pts%tag + 1000
    end subroutine

    subroutine pass_on_opt(c)
        class(point), intent(inout), optional :: c(:)
        call bump_opt(c)
    end subroutine
end module

program class_array_type_dummy_02
    use class_array_type_dummy_02_m
    implicit none
    class(point), allocatable :: cloud(:)
    allocate(point3 :: cloud(3))
    cloud%tag = [1, 2, 3]
    select type (cloud)
    type is (point3)
        cloud%z = -1
    end select
    call pass_on_opt(cloud)
    if (any(cloud%tag /= [1001, 1002, 1003])) error stop 1
    select type (cloud)
    type is (point3)
        if (any(cloud%z /= -1)) error stop 2
    end select
    print *, "OK"
end program
