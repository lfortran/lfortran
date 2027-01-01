module allocate_source_poly_scalar_01_mod
    implicit none

    type, abstract :: base_t
    contains
        procedure(check_i), deferred :: check
        procedure(bump_i), deferred :: bump
    end type

    abstract interface
        subroutine check_i(this, expected)
            import base_t
            class(base_t), intent(in) :: this
            integer, intent(in) :: expected
        end subroutine
        subroutine bump_i(this, delta)
            import base_t
            class(base_t), intent(inout) :: this
            integer, intent(in) :: delta
        end subroutine
    end interface

    type, extends(base_t) :: child_t
        integer :: x = 42
    contains
        procedure :: check => child_check
        procedure :: bump => child_bump
    end type

    type, extends(base_t) :: alloc_child_t
        integer :: tag = 5
        integer, allocatable :: vals(:)
    contains
        procedure :: check => alloc_child_check
        procedure :: bump => alloc_child_bump
    end type

    type :: concrete_base_t
        integer :: k = 1
    contains
        procedure :: get => cbase_get
    end type

    type, extends(concrete_base_t) :: mid_t
        integer :: m = 10
    contains
        procedure :: get => mid_get
    end type

    type, extends(mid_t) :: leaf_t
        integer :: n = 100
    contains
        procedure :: get => leaf_get
    end type

    type :: holder_t
        class(concrete_base_t), allocatable :: item
    end type

contains

    subroutine child_check(this, expected)
        class(child_t), intent(in) :: this
        integer, intent(in) :: expected
        if (this%x /= expected) error stop 1
    end subroutine

    subroutine child_bump(this, delta)
        class(child_t), intent(inout) :: this
        integer, intent(in) :: delta
        this%x = this%x + delta
    end subroutine

    subroutine alloc_child_check(this, expected)
        class(alloc_child_t), intent(in) :: this
        integer, intent(in) :: expected
        integer :: s
        s = this%tag
        if (allocated(this%vals)) s = s + sum(this%vals)
        if (s /= expected) error stop 2
    end subroutine

    subroutine alloc_child_bump(this, delta)
        class(alloc_child_t), intent(inout) :: this
        integer, intent(in) :: delta
        this%tag = this%tag + delta
        if (allocated(this%vals)) this%vals(1) = this%vals(1) + delta
    end subroutine

    integer function cbase_get(this)
        class(concrete_base_t), intent(in) :: this
        cbase_get = this%k
    end function

    integer function mid_get(this)
        class(mid_t), intent(in) :: this
        mid_get = this%k + this%m
    end function

    integer function leaf_get(this)
        class(leaf_t), intent(in) :: this
        leaf_get = this%k + this%m + this%n
    end function

    subroutine use_base(b, expected, expected_default)
        class(base_t), intent(in) :: b
        integer, intent(in) :: expected
        integer, intent(in) :: expected_default
        class(base_t), allocatable :: s
        class(base_t), allocatable :: arr1(:)
        class(base_t), allocatable :: arr3(:)
        class(base_t), allocatable :: arr2d(:, :)
        class(base_t), allocatable :: arr0(:)
        class(base_t), allocatable :: arr_neg(:)
        class(base_t), allocatable :: arr_mold(:)
        class(*), allocatable :: uarr(:)
        class(*), allocatable :: uarr_mold(:)
        integer :: i, j

        ! Direct dispatch and scalar allocate
        call b%check(expected)
        allocate(s, source=b)
        call s%check(expected)

        ! Single-element array (exact MRE pattern)
        allocate(arr1(1), source=b)
        call arr1(1)%check(expected)
        if (.not. same_type_as(arr1, b)) error stop 10

        ! Multi-element array + mutation independence check
        allocate(arr3(3), source=b)
        do i = 1, 3
            call arr3(i)%check(expected)
        end do
        call arr3(2)%bump(7)
        call arr3(1)%check(expected)
        call arr3(3)%check(expected)

        ! 2D polymorphic array
        allocate(arr2d(2, 3), source=b)
        do j = 1, 3
            do i = 1, 2
                call arr2d(i, j)%check(expected)
            end do
        end do

        ! Zero-sized and negative-extent polymorphic arrays
        allocate(arr0(0), source=b)
        if (.not. allocated(arr0) .or. size(arr0) /= 0) error stop 11

        allocate(arr_neg(5:1), source=b)
        if (.not. allocated(arr_neg) .or. size(arr_neg) /= 0) error stop 13

        ! Polymorphic scalar MOLD= into class(base_t) array (runs dynamic default init)
        allocate(arr_mold(2), mold=b)
        if (size(arr_mold) /= 2) error stop 15
        if (.not. same_type_as(arr_mold, b)) error stop 16
        call arr_mold(1)%check(expected_default)
        call arr_mold(2)%check(expected_default)

        ! Limited polymorphic scalar SOURCE= and MOLD= into class(*) array
        allocate(uarr(2), source=b)
        if (.not. same_type_as(uarr, b)) error stop 17
        select type (uarr)
        class is (base_t)
            call uarr(1)%check(expected)
            call uarr(2)%check(expected)
        class default
            error stop 18
        end select

        allocate(uarr_mold(2), mold=b)
        if (.not. same_type_as(uarr_mold, b)) error stop 19
        select type (uarr_mold)
        class is (base_t)
            call uarr_mold(1)%check(expected_default)
            call uarr_mold(2)%check(expected_default)
        class default
            error stop 24
        end select
    end subroutine

    integer function eval_base_via_array(b)
        class(concrete_base_t), intent(in) :: b
        class(concrete_base_t), allocatable :: arr(:)
        allocate(arr(2), source=b)
        eval_base_via_array = arr(1)%get() + arr(2)%get()
    end function

    subroutine test_select_type_source(b, expected)
        class(concrete_base_t), intent(in) :: b
        integer, intent(in) :: expected
        class(concrete_base_t), allocatable :: arr(:)
        select type (b)
        class is (mid_t)
            allocate(arr(2), source=b)
            if (arr(1)%get() /= expected) error stop 20
            if (arr(2)%get() /= expected) error stop 21
            if (.not. same_type_as(arr, b)) error stop 22
        class default
            error stop 23
        end select
    end subroutine

    subroutine test_upoly_scalar(u, expected_int, expected_str)
        class(*), intent(in) :: u
        integer, intent(in) :: expected_int
        character(len=*), intent(in) :: expected_str
        class(*), allocatable :: arr(:)
        class(*), allocatable :: arr_mold(:)
        class(*), allocatable :: arr0(:)

        allocate(arr(2), source=u)
        if (.not. same_type_as(arr, u)) error stop 30
        select type (arr)
        type is (child_t)
            if (arr(1)%x /= expected_int .or. arr(2)%x /= expected_int) error stop 31
        type is (integer)
            if (arr(1) /= expected_int .or. arr(2) /= expected_int) error stop 32
        type is (character(len=*))
            if (arr(1) /= expected_str .or. arr(2) /= expected_str) error stop 33
        class default
            error stop 34
        end select

        allocate(arr_mold(2), mold=u)
        if (.not. same_type_as(arr_mold, u)) error stop 35

        allocate(arr0(0), source=u)
        if (.not. allocated(arr0) .or. size(arr0) /= 0) error stop 36
    end subroutine

end module

program allocate_source_poly_scalar_01
    use allocate_source_poly_scalar_01_mod
    implicit none

    class(concrete_base_t), allocatable :: b_alloc
    class(concrete_base_t), allocatable :: b_unalloc
    class(concrete_base_t), pointer :: b_ptr
    class(concrete_base_t), allocatable :: arr(:)
    type(leaf_t), target :: leaf_tgt
    type(holder_t) :: holder

    ! Abstract base + extended structure constructors
    call use_base(child_t(), 42, 42)
    call use_base(child_t(99), 99, 42)

    ! Extended type with allocatable component
    call use_base(alloc_child_t(), 5, 5)
    call use_base(alloc_child_t(10, [1, 2, 3]), 16, 5)

    ! Function receiving structure constructor for polymorphic dummy
    if (eval_base_via_array(concrete_base_t()) /= 2) error stop 40
    if (eval_base_via_array(mid_t(2, 20)) /= 44) error stop 41
    if (eval_base_via_array(leaf_t(3, 30, 300)) /= 666) error stop 42

    ! ClassToClass cast inside select type
    call test_select_type_source(leaf_t(3, 30, 300), 333)

    ! Allocatable, pointer, and struct-component polymorphic scalar sources
    allocate(b_alloc, source=leaf_t(4, 40, 400))
    allocate(arr(2), source=b_alloc)
    if (arr(1)%get() /= 444 .or. arr(2)%get() /= 444) error stop 43
    if (.not. same_type_as(arr, b_alloc)) error stop 44
    deallocate(arr)

    leaf_tgt = leaf_t(5, 50, 500)
    b_ptr => leaf_tgt
    allocate(arr(2), source=b_ptr)
    if (arr(1)%get() /= 555 .or. arr(2)%get() /= 555) error stop 45
    if (.not. same_type_as(arr, b_ptr)) error stop 46
    deallocate(arr)

    allocate(holder%item, source=mid_t(6, 60))
    allocate(arr(2), source=holder%item)
    if (arr(1)%get() /= 66 .or. arr(2)%get() /= 66) error stop 47
    if (.not. same_type_as(arr, holder%item)) error stop 48
    deallocate(arr)

    ! Unallocated concrete polymorphic MOLD= takes declared type (F2018 7.3.2.3)
    allocate(arr(2), mold=b_unalloc)
    if (size(arr) /= 2) error stop 49
    if (.not. same_type_as(arr, concrete_base_t())) error stop 50
    if (arr(1)%get() /= 1 .or. arr(2)%get() /= 1) error stop 51
    deallocate(arr)

    ! Unlimited polymorphic scalar dummy -> class(*) array SOURCE= and MOLD=
    call test_upoly_scalar(child_t(77), 77, "")
    call test_upoly_scalar(123, 123, "")
    call test_upoly_scalar("hello", 0, "hello")

    print *, "ok"
end program
