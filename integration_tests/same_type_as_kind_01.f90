! SAME_TYPE_AS and EXTENDS_TYPE_OF do not consider kind type parameters
! (16.9.183, 16.9.80), while SELECT TYPE and the reallocation of a
! polymorphic variable in an assignment do.
module same_type_as_kind_01_m
    implicit none
    type :: t(k)
        integer, kind :: k = 4
        real(k) :: x = 0
    end type
    type, extends(t) :: e(k2)
        integer, kind :: k2 = 4
        integer(k2) :: i = 0
    end type
    type :: u
        integer :: j = 0
    end type
contains
    logical function same(a, b)
        class(*), intent(in) :: a, b
        same = same_type_as(a, b)
    end function
    logical function extends(a, mold)
        class(*), intent(in) :: a, mold
        extends = extends_type_of(a, mold)
    end function
    integer function guard(a)
        class(*), intent(in) :: a
        select type (a)
        type is (t(4))
            guard = 4
        type is (t(8))
            guard = 8
        type is (e(4, 4))
            guard = 44
        type is (e(4, 8))
            guard = 48
        class default
            guard = 0
        end select
    end function
end module

program same_type_as_kind_01
    use same_type_as_kind_01_m
    implicit none
    type(t(4)) :: t4
    type(t(8)) :: t8
    type(e(4, 4)) :: e44
    type(e(4, 8)) :: e48
    type(e(8, 4)) :: e84
    type(u) :: u0
    class(*), allocatable :: p, q
    class(t(4)), allocatable :: c4

    ! Statically known dynamic types.
    if (.not. same_type_as(t4, t8)) error stop 1
    if (.not. same_type_as(e44, e84)) error stop 2
    if (.not. same_type_as(e44, e48)) error stop 3
    if (same_type_as(t4, e44)) error stop 4
    if (same_type_as(t8, u0)) error stop 5
    if (.not. extends_type_of(e84, t4)) error stop 6
    if (.not. extends_type_of(e48, t8)) error stop 7
    if (.not. extends_type_of(e44, e84)) error stop 8
    if (extends_type_of(t4, e84)) error stop 9
    if (extends_type_of(u0, t4)) error stop 10

    ! Dynamic types known at run time only.
    if (.not. same(t4, t8)) error stop 11
    if (.not. same(e44, e84)) error stop 12
    if (same(t4, e44)) error stop 13
    if (same(t8, u0)) error stop 14
    if (.not. extends(e84, t4)) error stop 15
    if (.not. extends(e48, e84)) error stop 16
    if (extends(t4, e84)) error stop 17
    if (extends(u0, t8)) error stop 18

    ! A polymorphic variable of a declared type with kind type parameters.
    allocate(e(4, 8) :: c4)
    if (.not. same_type_as(c4, e84)) error stop 19
    if (.not. extends_type_of(c4, t8)) error stop 20
    if (same_type_as(c4, t8)) error stop 21

    ! SELECT TYPE distinguishes the kind type parameters.
    if (guard(t4) /= 4 .or. guard(t8) /= 8) error stop 22
    if (guard(e44) /= 44 .or. guard(e48) /= 48 .or. guard(e84) /= 0) error stop 23
    if (guard(c4) /= 48) error stop 24

    ! An assignment to an allocated polymorphic variable gives it the
    ! dynamic type of the value, kind type parameters included.
    t8%x = 2.5_8
    p = t4
    if (guard(p) /= 4) error stop 25
    p = t8
    if (guard(p) /= 8) error stop 26
    select type (p)
    type is (t(8))
        if (p%x /= 2.5_8) error stop 27
    end select
    allocate(q, source=e44)
    if (.not. same(p, t4) .or. .not. same(q, e48)) error stop 28
    if (.not. extends(q, p)) error stop 29
    call assign_ext(c4)
    if (guard(c4) /= 44) error stop 30
    print *, "ok"
contains
    ! The dynamic types of the variable and the value differ in a kind type
    ! parameter of the extension only.
    subroutine assign_ext(a)
        class(t(4)), allocatable, intent(inout) :: a
        class(t(4)), allocatable :: b
        type(e(4, 4)) :: v
        v%x = 1
        v%i = 7
        allocate(b, source=v)
        if (guard(a) /= 48) error stop 31
        a = b
        select type (a)
        type is (e(4, 4))
            if (a%i /= 7 .or. a%x /= 1) error stop 32
        class default
            error stop 33
        end select
    end subroutine
end program
