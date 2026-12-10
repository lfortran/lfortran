! A TARGET array may be the actual of a class(*), pointer, intent(in) array
! dummy (F2018 15.5.2.7). GFortran rejects this with the older F2008 rule.
module pointer_intent_in_09_mod
    implicit none
    type :: t
        integer :: v = 0
    end type
contains
    integer function first(p)
        class(*), pointer, intent(in) :: p(:)
        if (.not. associated(p)) error stop 1
        select type (p)
        type is (integer)
            first = p(lbound(p, 1))
        type is (t)
            first = p(lbound(p, 1))%v
        class default
            error stop 2
        end select
    end function

    real function corner(p)
        class(*), pointer, intent(in) :: p(:,:)
        select type (p)
        type is (real)
            corner = p(ubound(p, 1), ubound(p, 2))
        class default
            error stop 3
        end select
    end function
end module

program pointer_intent_in_09
    use pointer_intent_in_09_mod
    implicit none
    integer, target :: ia(3)
    integer, allocatable, target :: ib(:)
    real, target :: r(2, 2)
    type(t), target :: a(2)
    type(t), allocatable, target :: b(:)

    ia = [1, 2, 3]
    allocate(ib(0:2))
    ib = [4, 5, 6]
    r = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    a%v = [7, 8]
    allocate(b(2))
    b%v = [9, 10]

    if (first(ia) /= 1) error stop 10
    if (first(ib) /= 4) error stop 11
    if (first(ia(2:3)) /= 2) error stop 12
    if (first(a) /= 7) error stop 13
    if (first(b) /= 9) error stop 14
    if (abs(corner(r) - 4.0) > 1e-6) error stop 15
    print *, first(ia), first(ib), first(a), first(b), corner(r)
end program
