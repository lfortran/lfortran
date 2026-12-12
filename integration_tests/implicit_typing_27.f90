module implicit_typing_27_base_mod
    private
    public :: Base
    type, abstract :: Base
    contains
        procedure :: is_disabled
    end type
contains
    logical function is_disabled(this)
        class(Base), intent(in) :: this
        is_disabled = .false.
    end function
end module

module implicit_typing_27_child_mod
    use implicit_typing_27_base_mod
    private
    public :: Child, Holder
    type :: Holder
        class(Child), pointer :: p => null()
    contains
        procedure :: is_disabled
    end type
    type, abstract, extends(Base) :: Child
        type(Holder) :: h
    end type
contains
    logical function is_disabled(this)
        class(Holder), intent(in) :: this
        is_disabled = this%p%is_disabled()
    end function
end module

module implicit_typing_27_concrete_mod
    use implicit_typing_27_child_mod
    implicit none
    type, extends(Child) :: ConcreteA
    end type
    type, extends(Child) :: ConcreteB
    contains
        procedure :: is_disabled => concrete_b_is_disabled
    end type
contains
    logical function concrete_b_is_disabled(this)
        class(ConcreteB), intent(in) :: this
        concrete_b_is_disabled = .true.
    end function
end module

program implicit_typing_27
    use implicit_typing_27_concrete_mod
    implicit none
    type(ConcreteA), target :: a
    type(ConcreteB), target :: b

    a%h%p => a
    if (a%h%is_disabled()) error stop 1

    b%h%p => b
    if (.not. b%h%is_disabled()) error stop 2

    print *, "ok"
end program
