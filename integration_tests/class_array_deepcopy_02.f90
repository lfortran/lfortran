module class_array_deepcopy_02_mod
    implicit none

    integer :: final_count = 0
    integer :: zero_final_count = 0

    type :: inner_t
        character(len=6) :: tag = "init"
        integer, allocatable :: vals(:)
    contains
        procedure :: assign_inner
        generic :: assignment(=) => assign_inner
    end type

    type :: base_t
        integer :: id = -1
    end type

    type, extends(base_t) :: child_t
        type(inner_t) :: inner
    contains
        final :: child_final
    end type

    type :: box_t
        class(base_t), allocatable :: items(:)
        class(*), allocatable :: any_items(:)
    end type

contains

    subroutine assign_inner(lhs, rhs)
        class(inner_t), intent(inout) :: lhs
        type(inner_t), intent(in) :: rhs
        if (lhs%tag /= "init  ") error stop 99
        lhs%tag = rhs%tag
        if (allocated(lhs%vals)) deallocate(lhs%vals)
        if (allocated(rhs%vals)) then
            allocate(lhs%vals(size(rhs%vals)))
            lhs%vals = rhs%vals
        end if
    end subroutine

    impure elemental subroutine child_final(self)
        type(child_t), intent(inout) :: self
        final_count = final_count + 1
        if (self%id == 0) then
            zero_final_count = zero_final_count + 1
        end if
    end subroutine

end module

program class_array_deepcopy_02
    use class_array_deepcopy_02_mod
    implicit none

    type(box_t) :: a, b
    type(child_t) :: src(2)

    src(1)%id = 10
    src(1)%inner%tag = "first"
    allocate(src(1)%inner%vals(3))
    src(1)%inner%vals = [1, 2, 3]

    src(2)%id = 20
    src(2)%inner%tag = "second"
    allocate(src(2)%inner%vals(2))
    src(2)%inner%vals = [4, 5]

    allocate(a%items, source=src)
    allocate(a%any_items, source=src)

    final_count = 0
    zero_final_count = 0

    b = a

    if (final_count /= 0) error stop 1
    if (zero_final_count /= 0) error stop 2

    select type (it => b%items)
    type is (child_t)
        if (size(it) /= 2) error stop 3
        if (it(1)%id /= 10 .or. it(2)%id /= 20) error stop 4
        if (trim(it(1)%inner%tag) /= "first" .or. trim(it(2)%inner%tag) /= "second") error stop 5
        if (.not. allocated(it(1)%inner%vals) .or. any(it(1)%inner%vals /= [1, 2, 3])) error stop 6
        if (.not. allocated(it(2)%inner%vals) .or. any(it(2)%inner%vals /= [4, 5])) error stop 7
    class default
        error stop 8
    end select

    select type (it => b%any_items)
    type is (child_t)
        if (size(it) /= 2) error stop 9
        if (it(1)%id /= 10 .or. it(2)%id /= 20) error stop 10
        if (trim(it(1)%inner%tag) /= "first" .or. trim(it(2)%inner%tag) /= "second") error stop 11
        if (.not. allocated(it(1)%inner%vals) .or. any(it(1)%inner%vals /= [1, 2, 3])) error stop 12
        if (.not. allocated(it(2)%inner%vals) .or. any(it(2)%inner%vals /= [4, 5])) error stop 13
    class default
        error stop 14
    end select

    print *, "ok"
end program
