! Private module-level `interface assignment(=)` must not be applied outside
! its defining module, while remaining active inside the module and its
! submodules.
module defined_assignment_13_m1
    implicit none
    private
    public :: t1, assign_in_m1, assign_in_m1_sub
    type :: t1
        integer :: n = 0
    end type
    interface assignment(=)
        module procedure copy1
    end interface
    interface
        module subroutine assign_in_m1_sub(a, b)
            type(t1), intent(out) :: a
            type(t1), intent(in) :: b
        end subroutine
    end interface
contains
    subroutine copy1(left, right)
        type(t1), intent(out) :: left
        type(t1), intent(in) :: right
        left%n = -right%n
    end subroutine

    subroutine assign_in_m1(a, b)
        type(t1), intent(out) :: a
        type(t1), intent(in) :: b
        a = b
    end subroutine
end module

submodule (defined_assignment_13_m1) defined_assignment_13_m1_sub
contains
    module subroutine assign_in_m1_sub(a, b)
        type(t1), intent(out) :: a
        type(t1), intent(in) :: b
        a = b
    end subroutine
end submodule

module defined_assignment_13_m2
    implicit none
    private :: assignment(=)
    type :: t2
        integer :: n = 0
    end type
    interface assignment(=)
        module procedure copy2
    end interface
contains
    subroutine copy2(left, right)
        type(t2), intent(out) :: left
        type(t2), intent(in) :: right
        left%n = -right%n
    end subroutine

    subroutine assign_in_m2(a, b)
        type(t2), intent(out) :: a
        type(t2), intent(in) :: b
        a = b
    end subroutine
end module

module defined_assignment_13_m3
    implicit none
    private
    public :: t3, assignment(=)
    type :: t3
        integer :: n = 0
    end type
    interface assignment(=)
        module procedure copy3
    end interface
contains
    subroutine copy3(left, right)
        type(t3), intent(out) :: left
        type(t3), intent(in) :: right
        left%n = -right%n
    end subroutine
end module

module defined_assignment_13_m4
    use defined_assignment_13_m3
    implicit none
    private
    public :: t3, t4, assign_in_m4
    type :: t4
        integer :: n = 0
    end type
    interface assignment(=)
        module procedure copy4
    end interface
contains
    subroutine copy4(left, right)
        type(t4), intent(out) :: left
        type(t4), intent(in) :: right
        left%n = -right%n
    end subroutine

    subroutine assign_in_m4(a3, b3, a4, b4)
        type(t3), intent(out) :: a3
        type(t3), intent(in) :: b3
        type(t4), intent(out) :: a4
        type(t4), intent(in) :: b4
        a3 = b3
        a4 = b4
    end subroutine
end module

module defined_assignment_13_m5
    implicit none
    type :: t5
        integer :: n = 0
    end type
    interface assignment(=)
        module procedure copy5
    end interface
    private
    public :: t5
contains
    subroutine copy5(left, right)
        type(t5), intent(out) :: left
        type(t5), intent(in) :: right
        left%n = -right%n
    end subroutine
end module

program defined_assignment_13
    implicit none
    call test_default_private()
    call test_explicit_private()
    call test_explicit_public()
    call test_only_without_assign()
    call test_reexport_private()
    call test_private_after_interface()
    print *, "ok"
contains
    subroutine test_default_private()
        use defined_assignment_13_m1
        type(t1) :: a, b
        b%n = 7
        a = b
        if (a%n /= 7) error stop 1
        call assign_in_m1(a, b)
        if (a%n /= -7) error stop 2
        call assign_in_m1_sub(a, b)
        if (a%n /= -7) error stop 3
    end subroutine

    subroutine test_explicit_private()
        use defined_assignment_13_m2
        type(t2) :: a, b
        b%n = 9
        a = b
        if (a%n /= 9) error stop 4
        call assign_in_m2(a, b)
        if (a%n /= -9) error stop 5
    end subroutine

    subroutine test_explicit_public()
        use defined_assignment_13_m3
        type(t3) :: a, b
        b%n = 11
        a = b
        if (a%n /= -11) error stop 6
    end subroutine

    subroutine test_only_without_assign()
        use defined_assignment_13_m3, only: t3
        type(t3) :: a, b
        b%n = 11
        a = b
        if (a%n /= 11) error stop 7
    end subroutine

    subroutine test_reexport_private()
        use defined_assignment_13_m4
        type(t3) :: a3, b3
        type(t4) :: a4, b4
        b3%n = 11
        b4%n = 13
        a3 = b3
        a4 = b4
        if (a3%n /= 11) error stop 8
        if (a4%n /= 13) error stop 9
        call assign_in_m4(a3, b3, a4, b4)
        if (a3%n /= -11) error stop 10
        if (a4%n /= -13) error stop 11
    end subroutine

    subroutine test_private_after_interface()
        use defined_assignment_13_m5
        type(t5) :: a, b
        b%n = 5
        a = b
        if (a%n /= 5) error stop 12
    end subroutine
end program
