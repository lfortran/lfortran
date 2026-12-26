! The logical operators bound to a type, when an interface for the same
! operator is accessible, when the type is the right operand and when the
! operator is inherited.
module operator_logical_type_bound_01_list
    implicit none

    type :: list_t
        integer, allocatable :: v(:)
    end type

    interface operator(.neqv.)
        module procedure lists_disjoint
    end interface
    interface operator(.eqv.)
        module procedure lists_overlap
    end interface
    interface operator(.and.)
        module procedure lists_common
    end interface
    interface operator(.or.)
        module procedure lists_total
    end interface

contains

    integer function lists_common(a, b) result(n)
        type(list_t), intent(in) :: a, b
        integer :: i
        n = 0
        do i = 1, size(a%v)
            if (any(b%v == a%v(i))) n = n + 1
        end do
    end function

    integer function lists_total(a, b) result(n)
        type(list_t), intent(in) :: a, b
        n = size(a%v) + size(b%v)
    end function

    logical function lists_overlap(a, b) result(r)
        type(list_t), intent(in) :: a, b
        r = lists_common(a, b) > 0
    end function

    logical function lists_disjoint(a, b) result(r)
        type(list_t), intent(in) :: a, b
        r = lists_common(a, b) == 0
    end function

end module

module operator_logical_type_bound_01_flags
    use operator_logical_type_bound_01_list
    implicit none

    type :: flags_t
        logical :: up = .false.
        logical :: down = .false.
    contains
        procedure, private :: flags_eqv
        procedure, private :: flags_neqv
        procedure, private :: flags_and
        procedure, private :: flags_or
        procedure, private, pass(b) :: number_or
        generic :: operator(.eqv.) => flags_eqv
        generic :: operator(.neqv.) => flags_neqv
        generic :: operator(.and.) => flags_and
        generic :: operator(.or.) => flags_or, number_or
    end type

    type, extends(flags_t) :: named_flags_t
        integer :: id = 0
    end type

contains

    elemental logical function flags_eqv(a, b) result(r)
        class(flags_t), intent(in) :: a, b
        r = (a%up .eqv. b%up) .and. (a%down .eqv. b%down)
    end function

    elemental logical function flags_neqv(a, b) result(r)
        class(flags_t), intent(in) :: a, b
        r = (a%up .neqv. b%up) .or. (a%down .neqv. b%down)
    end function

    elemental function flags_and(a, b) result(r)
        class(flags_t), intent(in) :: a, b
        type(flags_t) :: r
        r%up = a%up .and. b%up
        r%down = a%down .and. b%down
    end function

    elemental function flags_or(a, b) result(r)
        class(flags_t), intent(in) :: a, b
        type(flags_t) :: r
        r%up = a%up .or. b%up
        r%down = a%down .or. b%down
    end function

    elemental integer function number_or(k, b) result(r)
        integer, intent(in) :: k
        class(flags_t), intent(in) :: b
        r = k + merge(1, 0, b%up) + merge(2, 0, b%down)
    end function

end module

program operator_logical_type_bound_01
    use operator_logical_type_bound_01_flags
    implicit none
    type(flags_t) :: a, b, c, x(2), y(2)
    type(named_flags_t) :: n
    type(list_t) :: l, m
    logical :: t, f

    a = flags_t(.true., .false.)
    b = flags_t(.true., .true.)
    if (a .eqv. b) error stop 1
    if (.not. (a .neqv. b)) error stop 2
    c = a .and. b
    if (.not. c%up .or. c%down) error stop 3
    c = a .or. b
    if (.not. c%up .or. .not. c%down) error stop 4

    ! The type is only the right operand
    if ((10 .or. b) /= 13) error stop 5
    if (any((10 .or. [a, b]) /= [11, 13])) error stop 6

    ! Arrays
    x = [a, b]
    y = [a, a]
    if (any((x .eqv. y) .neqv. [.true., .false.])) error stop 7
    if (any((x .neqv. b) .neqv. [.true., .false.])) error stop 8
    y = x .and. a
    if (any(y%down)) error stop 9

    ! Inherited
    n%down = .true.
    if (.not. (n .neqv. a)) error stop 10
    if (n .eqv. a) error stop 11
    c = n .or. a
    if (.not. (c .eqv. b)) error stop 12

    ! The procedures of the interfaces
    l = list_t([1, 2, 3])
    m = list_t([3, 4])
    if ((l .and. m) /= 1) error stop 13
    if ((l .or. m) /= 5) error stop 14
    if (l .neqv. m) error stop 15
    if (.not. (l .eqv. m)) error stop 16

    ! The intrinsic operations
    t = .true.
    f = .false.
    if (t .eqv. f) error stop 17
    if (.not. (t .neqv. f)) error stop 18
    if (.not. (t .or. f)) error stop 19
    if (t .and. f) error stop 20
    print *, "ok"
end program
