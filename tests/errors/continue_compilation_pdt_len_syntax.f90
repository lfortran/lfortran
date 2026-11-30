! Syntax errors (and forms the parser does not accept yet) involving type
! parameters of parameterized derived types. Each subroutine contains exactly
! one error, so that one error does not hide the others.

! Invalid: a type-param-name-list cannot be empty (R727, 7.5.2.1)
subroutine empty_type_param_name_list()
    implicit none
    type :: t()
        real :: a
    end type
end subroutine

! Invalid: an asterisk is not a type-param-name (R727, 7.5.2.1)
subroutine asterisk_in_type_param_name_list()
    implicit none
    type :: t(*)
        real :: a
    end type
end subroutine

! Invalid: a colon is not a type-param-name (R727, 7.5.2.1)
subroutine colon_in_type_param_name_list()
    implicit none
    type :: t(:)
        real :: a
    end type
end subroutine

! Invalid: the type-param-name-list is not closed (R727, 7.5.2.1)
subroutine unclosed_type_param_name_list()
    implicit none
    type :: t(n
        integer, len :: n
        real :: a(n)
    end type
end subroutine

! Invalid: a type-param-spec-list cannot be empty (R754, 7.5.9)
subroutine empty_type_param_spec_list()
    implicit none
    type :: t(n)
        integer, len :: n = 2
        real :: a(n)
    end type
    type(t()) :: x
    x%a = 1
end subroutine

! Invalid: EXTENDS takes a parent type name only, not a derived-type-spec
! with type parameter values (R728, 7.5.7.1)
subroutine extends_with_type_param_values()
    implicit none
    type :: base(n)
        integer, len :: n
        real :: a(n)
    end type
    type, extends(base(3)) :: ext
        real :: b
    end type
end subroutine

! The following three forms are syntactically valid (R701 allows `*` and `:`
! as a type-param-value) and are rejected by constraints. They are here
! because the parser does not accept them yet; once it does, they belong in
! continue_compilation_pdt_len.f90.

! Invalid: an asterisk as a type-param-value in the derived-type-spec of a
! structure constructor (C7100, 7.5.9)
subroutine asterisk_in_structure_constructor()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(2)) :: x
    x = t(*)([1.0, 2.0])
end subroutine

! Invalid: an asterisk in an ALLOCATE type-spec when the allocate-object is
! not a dummy argument with an assumed type parameter (C939, 9.7.1.1)
subroutine asterisk_in_allocate_of_local()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(:)), allocatable :: x
    allocate(t(*) :: x)
end subroutine

! Invalid: a CLASS IS type guard gives a deferred (colon) len type
! parameter; every len type parameter must be assumed (C1165, 11.1.11.1)
subroutine colon_in_class_is_guard(x)
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    class(*), intent(in) :: x
    select type (x)
    class is (t(:))
        print *, 'matched'
    end select
end subroutine
