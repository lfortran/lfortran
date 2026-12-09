! An interface-block assignment(=) in a module is not a type-bound binding of
! types declared in that module:
! - It is only accessible where assignment(=) is in scope (not via
!   `use m, only: st`).
! - It is not applied to derived-type components or parent components during
!   intrinsic assignment (F2018 10.2.1.3 p13 applies only type-bound defined
!   assignment to components).
! - Having an interface-block assignment(=) in scope does not hide a
!   type-bound assignment(=) on an extended type when the interface block has
!   no matching specific.
! See https://github.com/lfortran/lfortran/issues/17721

module defined_assignment_extended_type_03_m_type
    implicit none

    type :: st_t
        integer :: state = 0
    end type

    type, extends(st_t) :: same_mod_ext_t
        integer :: extra = 0
    end type

    type :: same_mod_wrap_t
        type(st_t) :: c
        integer :: tag = 0
    end type

    interface assignment(=)
        module procedure st_assign
    end interface

contains

    subroutine st_assign(to, from)
        type(st_t), intent(inout) :: to
        type(st_t), intent(in) :: from
        to%state = from%state + 100
    end subroutine

    subroutine check_same_module()
        type(st_t) :: x, y
        type(same_mod_ext_t) :: a, b
        type(same_mod_wrap_t) :: w1, w2

        x%state = 5
        y = x
        if (y%state /= 105) error stop 1

        a%state = 5
        a%extra = 7
        b = a
        if (b%state /= 5 .or. b%extra /= 7) error stop 2

        b = same_mod_ext_t(9, 11)
        if (b%state /= 9 .or. b%extra /= 11) error stop 3

        w1%c%state = 6
        w1%tag = 8
        w2 = w1
        if (w2%c%state /= 6 .or. w2%tag /= 8) error stop 4

        w2 = same_mod_wrap_t(st_t(10), 12)
        if (w2%c%state /= 10 .or. w2%tag /= 12) error stop 5
    end subroutine

end module

! The interface-block specific here is never referenced by any assignment, so
! mistakenly emitting a component-copy call to it fails at link time too.
module defined_assignment_extended_type_03_m_unref
    implicit none

    type :: st_unref_t
        integer :: state = 0
    end type

    interface assignment(=)
        module procedure st_unref_assign
    end interface

contains

    subroutine st_unref_assign(to, from)
        type(st_unref_t), intent(inout) :: to
        type(st_unref_t), intent(in) :: from
        to%state = from%state + 100
    end subroutine

end module

module defined_assignment_extended_type_03_m_class
    implicit none

    type :: cst_t
        integer :: state = 0
    end type

    interface assignment(=)
        module procedure cst_assign
    end interface

contains

    subroutine cst_assign(to, from)
        class(cst_t), intent(inout) :: to
        class(cst_t), intent(in) :: from
        to%state = from%state + 200
    end subroutine

end module

! None of the interface-block assignment(=) generics are imported here.
module defined_assignment_extended_type_03_m_only
    use defined_assignment_extended_type_03_m_type, only: st_t
    use defined_assignment_extended_type_03_m_unref, only: st_unref_t
    use defined_assignment_extended_type_03_m_class, only: cst_t
    implicit none

    type, extends(st_t) :: ext_only_t
        integer :: extra = 0
    end type

    type, extends(st_unref_t) :: ext_unref_only_t
        integer :: extra = 0
    end type

    type, extends(cst_t) :: cext_only_t
        integer :: extra = 0
    end type

    type :: wrap_only_t
        type(st_t) :: c
        integer :: tag = 0
    end type

    type :: wrap_unref_only_t
        type(st_unref_t) :: c
        integer :: tag = 0
    end type

contains

    subroutine check_use_only()
        type(st_t) :: sx, sy
        type(ext_only_t) :: a, b
        type(ext_unref_only_t) :: ua, ub
        type(cext_only_t) :: ca, cb
        type(wrap_only_t) :: w1, w2
        type(wrap_unref_only_t) :: uw1, uw2

        sx%state = 5
        sy = sx
        if (sy%state /= 5) error stop 10

        a%state = 5
        a%extra = 7
        b = a
        if (b%state /= 5 .or. b%extra /= 7) error stop 11

        ua%state = 5
        ua%extra = 7
        ub = ua
        if (ub%state /= 5 .or. ub%extra /= 7) error stop 12

        ca%state = 5
        ca%extra = 7
        cb = ca
        if (cb%state /= 5 .or. cb%extra /= 7) error stop 13

        w1%c%state = 6
        w1%tag = 8
        w2 = w1
        if (w2%c%state /= 6 .or. w2%tag /= 8) error stop 14

        uw1%c%state = 6
        uw1%tag = 8
        uw2 = uw1
        if (uw2%c%state /= 6 .or. uw2%tag /= 8) error stop 15
    end subroutine

end module

! All interface-block assignment(=) generics are imported here.
module defined_assignment_extended_type_03_m_all
    use defined_assignment_extended_type_03_m_type
    use defined_assignment_extended_type_03_m_unref
    use defined_assignment_extended_type_03_m_class
    implicit none

    type, extends(st_t) :: ext_all_t
        integer :: extra = 0
    end type

    type, extends(st_unref_t) :: ext_unref_all_t
        integer :: extra = 0
    end type

    type, extends(cst_t) :: cext_all_t
        integer :: extra = 0
    end type

    type, extends(st_t) :: ext_tbp_t
        integer :: extra = 0
    contains
        procedure :: ext_tbp_assign
        generic :: assignment(=) => ext_tbp_assign
    end type

    type :: rhs_tbp_t
        integer :: val = 0
    contains
        procedure, pass(from) :: rhs_tbp_assign
        generic :: assignment(=) => rhs_tbp_assign
    end type

    type :: wrap_all_t
        type(st_t) :: c
        integer :: tag = 0
    end type

    type :: wrap_unref_all_t
        type(st_unref_t) :: c
        integer :: tag = 0
    end type

contains

    subroutine ext_tbp_assign(to, from)
        class(ext_tbp_t), intent(inout) :: to
        type(ext_tbp_t), intent(in) :: from
        to%state = from%state + 300
        to%extra = from%extra + 300
    end subroutine

    subroutine rhs_tbp_assign(to, from)
        type(st_t), intent(inout) :: to
        class(rhs_tbp_t), intent(in) :: from
        to%state = from%val + 400
    end subroutine

    subroutine check_use_all()
        type(st_t) :: sx, sy
        type(ext_all_t) :: a, b
        type(ext_unref_all_t) :: ua, ub
        type(cext_all_t) :: ca, cb
        type(ext_tbp_t) :: ta, tb
        type(rhs_tbp_t) :: ra
        type(wrap_all_t) :: w1, w2
        type(wrap_unref_all_t) :: uw1, uw2

        sx%state = 5
        sy = sx
        if (sy%state /= 105) error stop 20

        a%state = 5
        a%extra = 7
        b = a
        if (b%state /= 5 .or. b%extra /= 7) error stop 21

        ua%state = 5
        ua%extra = 7
        ub = ua
        if (ub%state /= 5 .or. ub%extra /= 7) error stop 22

        ca%state = 5
        ca%extra = 7
        cb%extra = 99
        cb = ca
        if (cb%state /= 205 .or. cb%extra /= 99) error stop 23

        ta%state = 5
        ta%extra = 7
        tb = ta
        if (tb%state /= 305 .or. tb%extra /= 307) error stop 24

        ra%val = 9
        sy = ra
        if (sy%state /= 409) error stop 27

        w1%c%state = 6
        w1%tag = 8
        w2 = w1
        if (w2%c%state /= 6 .or. w2%tag /= 8) error stop 25

        uw1%c%state = 6
        uw1%tag = 8
        uw2 = uw1
        if (uw2%c%state /= 6 .or. uw2%tag /= 8) error stop 26
    end subroutine

end module

! Explicit import of assignment(=) in an ONLY list.
module defined_assignment_extended_type_03_m_only_assign
    use defined_assignment_extended_type_03_m_type, only: st_t, assignment(=)
    use defined_assignment_extended_type_03_m_class, only: cst_t, assignment(=)
    implicit none

    type, extends(st_t) :: ext_oa_t
        integer :: extra = 0
    end type

    type, extends(cst_t) :: cext_oa_t
        integer :: extra = 0
    end type

contains

    subroutine check_only_with_assign()
        type(st_t) :: sx, sy
        type(ext_oa_t) :: a, b
        type(cext_oa_t) :: ca, cb

        sx%state = 5
        sy = sx
        if (sy%state /= 105) error stop 30

        a%state = 5
        a%extra = 7
        b = a
        if (b%state /= 5 .or. b%extra /= 7) error stop 31

        ca%state = 5
        ca%extra = 7
        cb%extra = 42
        cb = ca
        if (cb%state /= 205 .or. cb%extra /= 42) error stop 32
    end subroutine

end module

program defined_assignment_extended_type_03
    use defined_assignment_extended_type_03_m_type, only: check_same_module
    use defined_assignment_extended_type_03_m_only, only: check_use_only
    use defined_assignment_extended_type_03_m_all, only: check_use_all
    use defined_assignment_extended_type_03_m_only_assign, only: check_only_with_assign
    implicit none

    call check_same_module()
    call check_use_only()
    call check_use_all()
    call check_only_with_assign()
    print *, "ok"
end program
