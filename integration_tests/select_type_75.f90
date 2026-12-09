program select_type_75
    implicit none

    type :: base_t
        integer :: i = 1
    end type

    type, extends(base_t) :: mid_t
        integer :: j = 2
    end type

    type, extends(mid_t) :: leaf_t
        integer :: k = 3
    end type

    type, extends(base_t) :: sibling_t
        integer :: s = 4
    end type

    class(base_t), allocatable :: a
    class(*), allocatable :: u

    ! 1. Issue #18313: base before child/leaf, dynamic type leaf_t
    allocate(leaf_t :: a)
    if (classify(a) /= 3) error stop 1
    deallocate(a)

    ! 2. Dynamic type mid_t with base before mid before leaf
    allocate(mid_t :: a)
    if (classify(a) /= 2) error stop 2
    deallocate(a)

    ! 3. Dynamic type base_t
    allocate(base_t :: a)
    if (classify(a) /= 1) error stop 3
    deallocate(a)

    ! 4. Dynamic type sibling_t (unrelated branch of base_t)
    allocate(sibling_t :: a)
    if (classify(a) /= 4) error stop 4
    deallocate(a)

    ! 5. TYPE IS after CLASS IS must still win for exact match
    allocate(mid_t :: a)
    if (classify_with_type_is(a) /= 20) error stop 5
    deallocate(a)

    allocate(leaf_t :: a)
    if (classify_with_type_is(a) /= 30) error stop 6
    deallocate(a)

    ! 6. Unlimited polymorphic selector with parent CLASS IS before child CLASS IS
    allocate(leaf_t :: u)
    if (classify_unlimited(u) /= 3) error stop 7
    deallocate(u)

    allocate(mid_t :: u)
    if (classify_unlimited(u) /= 2) error stop 8
    deallocate(u)

    print *, "ok"

contains

    integer function classify(x) result(res)
        class(base_t), intent(in) :: x
        select type (x)
        class is (base_t)
            res = 1
            if (x%i /= 1) error stop 11
        class is (mid_t)
            res = 2
            if (x%i /= 1 .or. x%j /= 2) error stop 12
        class is (leaf_t)
            res = 3
            if (x%i /= 1 .or. x%j /= 2 .or. x%k /= 3) error stop 13
        class is (sibling_t)
            res = 4
            if (x%i /= 1 .or. x%s /= 4) error stop 14
        class default
            res = -1
        end select
    end function

    integer function classify_with_type_is(x) result(res)
        class(base_t), intent(in) :: x
        select type (x)
        class is (base_t)
            res = 10
        class is (leaf_t)
            res = 30
        type is (mid_t)
            res = 20
        class default
            res = -1
        end select
    end function

    integer function classify_unlimited(x) result(res)
        class(*), intent(in) :: x
        select type (x)
        class is (base_t)
            res = 1
        class is (mid_t)
            res = 2
        class is (leaf_t)
            res = 3
        class default
            res = -1
        end select
    end function

end program
