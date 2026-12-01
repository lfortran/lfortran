! Explicit-shape and assumed-rank class(point) dummies whose dynamic type
! extends point, passed on to type(point) array dummies (issue #17237)
module class_array_type_dummy_04_m
    implicit none
    type :: point
        integer :: tag
    end type
    type, extends(point) :: point3
        integer :: z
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

    subroutine pass_explicit(n, c, s)
        integer, intent(in) :: n
        class(point), intent(inout) :: c(n)
        integer, intent(out) :: s
        s = tag_sum(c)
        call bump(c)
    end subroutine

    subroutine pass_assumed_rank(c, s)
        class(point), intent(inout) :: c(..)
        integer, intent(out) :: s
        s = -1
        select rank (c)
        rank (1)
            s = tag_sum(c)
            call bump(c)
        end select
    end subroutine
end module

program class_array_type_dummy_04
    use class_array_type_dummy_04_m
    implicit none
    class(point), allocatable :: cloud(:)
    integer :: s
    allocate(point3 :: cloud(3))
    cloud%tag = [1, 2, 3]
    select type (cloud)
    type is (point3)
        cloud%z = -1
    end select
    call pass_explicit(3, cloud, s)
    if (s /= 6) error stop 1
    if (any(cloud%tag /= [101, 102, 103])) error stop 2
    call pass_assumed_rank(cloud, s)
    if (s /= 306) error stop 3
    if (any(cloud%tag /= [201, 202, 203])) error stop 4
    select type (cloud)
    type is (point3)
        if (any(cloud%z /= -1)) error stop 5
    end select
    print *, "OK"
end program
