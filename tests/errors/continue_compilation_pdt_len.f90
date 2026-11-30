! Semantic errors involving type parameters of parameterized derived types,
! with an emphasis on length type parameters. Each case is in its own
! program unit so that one error does not hide the others.

!------------------------------------------------------------------------
! Type parameter definitions (7.5.2, 7.5.3)
!------------------------------------------------------------------------

! Invalid: type parameter n is listed in the derived-type-stmt but never
! declared by a type-param-def-stmt (C747, 7.5.3.1)
subroutine param_listed_but_not_declared()
    implicit none
    type :: t(k, n)
        integer, kind :: k
        real(k) :: a(4)
    end type
    type(t(4, 3)) :: x
    x%a = 1
end subroutine

! Invalid: n is listed as a type parameter but declared as an ordinary
! component without KIND or LEN (C747, 7.5.3.1); the component n then also
! has the same name as the type parameter n (19.3.1)
subroutine param_declared_as_component()
    implicit none
    type :: t(n)
        integer :: n
        real :: a(3)
    end type
    type(t(3)) :: x
    x%a = 1
end subroutine

! Invalid: a type-param-def-stmt declares m, which is not in the type's
! type-param-name-list (C746, 7.5.3.1)
subroutine param_declared_but_not_listed()
    implicit none
    type :: t(n)
        integer, len :: n, m
        real :: a(n)
    end type
    type(t(3)) :: x
    x%a = 1
end subroutine

! Invalid: the same type-param-name appears twice in the derived-type-stmt
! (C736, 7.5.2.1)
subroutine duplicate_name_in_type_param_list()
    implicit none
    type :: t(n, n)
        integer, len :: n
        real :: a(n)
    end type
end subroutine

! Invalid: type parameter n is declared by two type-param-def-stmts
! (C747, 7.5.3.1)
subroutine param_declared_twice()
    implicit none
    type :: t(n)
        integer, len :: n
        integer, len :: n
        real :: a(n)
    end type
    type(t(3)) :: x
    x%a = 1
end subroutine

! Invalid: a type-param-def-stmt has both KIND and LEN; it takes exactly one
! type-param-attr-spec (R732, R734, 7.5.3.1)
subroutine both_kind_and_len()
    implicit none
    type :: t(n)
        integer, kind, len :: n
        real :: a(n)
    end type
    type(t(3)) :: x
    x%a = 1
end subroutine

! Invalid: a type parameter must be of type integer (R732
! integer-type-spec, 7.5.3.1)
subroutine real_type_param()
    implicit none
    type :: t(n)
        real, len :: n
        real :: a(3)
    end type
    type(t(3)) :: x
    x%a = 1
end subroutine

! Invalid: a type parameter must be scalar; type-param-decl has no
! array-spec (R733, 7.5.3.1)
subroutine array_type_param()
    implicit none
    type :: t(n)
        integer, len :: n(2)
        real :: a(3)
    end type
    type(t(3)) :: x
    x%a = 1
end subroutine

! Invalid: ALLOCATABLE is not a type-param-attr-spec (R732, R734, 7.5.3.1)
subroutine allocatable_type_param()
    implicit none
    type :: t(n)
        integer, len, allocatable :: n
        real :: a(3)
    end type
    type(t(3)) :: x
    x%a = 1
end subroutine

! Invalid: an access-spec cannot be given to a type parameter; PRIVATE is
! not a type-param-attr-spec (R732, R734, 7.5.3.1)
module private_type_param_m
    implicit none
    type :: t(n)
        integer, len, private :: n
        real :: a(n)
    end type
end module

! Invalid: LEN is a type-param-attr-spec, not an attr-spec of an ordinary
! entity outside a derived-type definition (R801, R802, 8.2)
subroutine len_attribute_outside_type()
    implicit none
    integer, len :: n
    n = 3
end subroutine

! Invalid: a SEQUENCE type cannot have type parameters (C745, 7.5.2.3)
subroutine sequence_type_with_params()
    implicit none
    type :: t(n)
        sequence
        integer, len :: n
        real :: a(n)
    end type
    type(t(3)) :: x
    x%a = 1
end subroutine

! Invalid: a derived type with the BIND attribute cannot have type
! parameters (C1802, 18.3.4)
subroutine bind_c_type_with_params()
    use iso_c_binding, only: c_int
    implicit none
    type, bind(c) :: t(k)
        integer, kind :: k = c_int
        integer(k) :: i
    end type
    type(t) :: x
    x%i = 1
end subroutine

!------------------------------------------------------------------------
! Components (7.5.4)
!------------------------------------------------------------------------

! Invalid: default initialization of a component whose bound depends on a
! len type parameter (C767, 7.5.4.6)
subroutine init_of_len_dependent_array_component()
    implicit none
    type :: t(n)
        integer, len :: n
        integer :: a(n) = 0
    end type
    type(t(3)) :: x
    print *, x%a
end subroutine

! Invalid: default initialization of a character component whose length is
! a len type parameter (C767, 7.5.4.6)
subroutine init_of_len_dependent_char_component()
    implicit none
    type :: t(n)
        integer, len :: n
        character(len=n) :: s = 'x'
    end type
    type(t(3)) :: x
    print *, x%s
end subroutine

! Invalid: an asterisk as a type-param-value in a component-def-stmt
! (C759, 7.5.4.1)
subroutine asterisk_in_component()
    implicit none
    type :: inner(m)
        integer, len :: m
        real :: b(m)
    end type
    type :: outer(n)
        integer, len :: n
        type(inner(*)) :: c
    end type
    type(outer(3)) :: x
    print *, x%n
end subroutine

!------------------------------------------------------------------------
! Derived-type specifiers (7.5.9)
!------------------------------------------------------------------------

! Invalid: more type-param-specs than the type has type parameters; the
! value 4 corresponds to no type parameter in type parameter order (7.5.9;
! not a numbered constraint, cf. C797, but always detectable at compile time)
subroutine too_many_type_param_values()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(3, 4)) :: x
    x%a = 1
end subroutine

! Invalid: len type parameter n has no default value and no type-param-spec
! gives it a value (C797, 7.5.9)
subroutine missing_type_param_value()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t) :: x
    x%a = 1
end subroutine

! Invalid: keyword m is not the name of a type parameter of t
! (C799, 7.5.9)
subroutine unknown_type_param_keyword()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(n=3, m=3)) :: x
    x%a = 1
end subroutine

! Invalid: a positional type-param-spec follows a keyword one
! (C798, 7.5.9)
subroutine positional_after_keyword()
    implicit none
    type :: t(n, m)
        integer, len :: n, m
        real :: a(n, m)
    end type
    type(t(n=3, 4)) :: x
    x%a = 1
end subroutine

! Invalid: type parameter n is given a value twice, once positionally and
! once by keyword (C797, 7.5.9)
subroutine type_param_value_given_twice()
    implicit none
    type :: t(n, m)
        integer, len :: n
        integer, len :: m = 2
        real :: a(n, m)
    end type
    type(t(3, n=4)) :: x
    x%a = 1
end subroutine

! Invalid: a type-param-spec-list is given for a type that is not
! parameterized (C796, 7.5.9)
subroutine type_params_for_plain_type()
    implicit none
    type :: plain
        real :: a(3)
    end type
    type(plain(3)) :: x
    x%a = 1
end subroutine

! Invalid: a type-param-value must be an integer expression
! (R701 scalar-int-expr, C1009, 7.2)
subroutine real_type_param_value()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(2.5)) :: x
    x%a = 1
end subroutine

! Invalid: the value of a kind type parameter is not a constant expression
! (C701, 7.2)
subroutine nonconstant_kind_value(m)
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
    integer, intent(in) :: m
    type(t(m, 3)) :: x
    x%a = 1
end subroutine

! Invalid: an asterisk is given for a kind type parameter; its value must
! be a constant expression (C701, 7.2)
module asterisk_for_kind_param_m
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
contains
    subroutine s(x)
        type(t(*, *)), intent(in) :: x
        print *, x%a
    end subroutine
end module

! Invalid: a colon is given for a kind type parameter; its value must be a
! constant expression (C701, 7.2)
subroutine colon_for_kind_param()
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
    type(t(:, :)), allocatable :: x
end subroutine

!------------------------------------------------------------------------
! Assumed (*) and deferred (:) type parameters (7.2, 7.5.9)
!------------------------------------------------------------------------

! Invalid: a deferred (colon) len type parameter on a local variable that
! is neither ALLOCATABLE nor POINTER (C702, 7.2)
subroutine colon_on_nonallocatable_local()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(:)) :: x
    print *, size(x%a)
end subroutine

! Invalid: a deferred (colon) len type parameter on a dummy argument that
! is neither ALLOCATABLE nor POINTER (C702, 7.2)
module colon_on_nonallocatable_dummy_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
contains
    subroutine s(x)
        type(t(:)), intent(in) :: x
        print *, x%a
    end subroutine
end module

! Invalid: a colon as a type-param-value in the derived-type-spec of a
! structure constructor (C702, 7.2)
subroutine colon_in_structure_constructor()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(:)), allocatable :: x
    x = t(:)([1.0, 2.0])
end subroutine

! Invalid: an assumed (asterisk) len type parameter on a local variable
! that is not a dummy argument (C7100, 7.5.9)
subroutine asterisk_on_local()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(*)) :: x
    print *, x%n
end subroutine

! Invalid: an assumed (asterisk) len type parameter on a named constant;
! only character named constants can assume their length (C7100, 7.5.9)
subroutine asterisk_on_named_constant()
    implicit none
    type :: t(n)
        integer, len :: n
        integer :: a(n)
    end type
    type(t(*)), parameter :: c = t(3)([1, 2, 3])
    print *, c%a
end subroutine

!------------------------------------------------------------------------
! Specification expressions and automatic objects (8.3, 10.1.11)
!------------------------------------------------------------------------

! Invalid: a module variable's len type parameter is given by a variable;
! m is a local variable of the module, so the value is not a restricted
! (specification) expression (C704, C1011, 10.1.11)
module nonconstant_len_of_module_variable_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    integer :: m = 3
    type(t(m)) :: x
end module

! Invalid: an automatic object (its len type parameter depends on a dummy
! argument) has the SAVE attribute (C814, 8.3)
subroutine automatic_object_with_save(m)
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    integer, intent(in) :: m
    type(t(m)), save :: x
    x%a = 1
end subroutine

! Invalid: an automatic object (its len type parameter depends on a dummy
! argument) has an initialization (C808, 8.2)
subroutine automatic_object_with_init(m)
    implicit none
    type :: t(n)
        integer, len :: n
        integer :: a(n)
    end type
    integer, intent(in) :: m
    type(t(m)) :: x = t(3)([1, 2, 3])
    print *, x%a
end subroutine

! Invalid: a len type parameter value refers to an OPTIONAL dummy argument,
! which is not allowed in a specification expression (C704, C1011, 10.1.11)
subroutine optional_dummy_in_len_value(m)
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    integer, intent(in), optional :: m
    type(t(m)) :: x
    x%a = 1
end subroutine

! Invalid: the len type parameter of a named constant is not given by a
! constant expression (C853, 8.5.13)
subroutine nonconstant_len_of_named_constant(m)
    implicit none
    type :: t(n)
        integer, len :: n
        integer :: a(n)
    end type
    integer, intent(in) :: m
    type(t(m)), parameter :: c = t(3)([1, 2, 3])
    print *, c%a
end subroutine

! Invalid: the len type parameter of the result of an elemental function
! depends on the value of a dummy argument instead of a specification
! inquiry (C15121, 15.9.1)
module elemental_result_len_from_dummy_value_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
contains
    elemental function f(m) result(r)
        integer, intent(in) :: m
        type(t(m)) :: r
        r%a = 0
    end function
end module

!------------------------------------------------------------------------
! Structure and array constructors (7.5.10, 7.8)
!------------------------------------------------------------------------

! Invalid: a structure constructor without a type-param-spec-list for a
! type whose len type parameter has no default value; type parameters are
! never inferred from the component values (C797, 7.5.9, 7.5.10)
subroutine constructor_without_required_len()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(3)) :: x
    x = t([1.0, 2.0, 3.0])
end subroutine

! Invalid: an array constructor without a type-spec whose values have
! different kind type parameters (C7120, 7.8)
subroutine array_constructor_kind_mismatch()
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
    type(t(4, 2)) :: x
    type(t(8, 2)) :: y
    x%a = 1
    y%a = 2
    print *, size([x, y])
end subroutine

!------------------------------------------------------------------------
! Type parameter inquiry (9.4.5)
!------------------------------------------------------------------------

! Invalid: a type parameter inquiry is not a variable and cannot be
! assigned to; n is not a component (C910, 9.4.2, 9.4.5)
subroutine assign_to_type_param_inquiry()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(3)) :: x
    x%n = 4
end subroutine

! Invalid: a type parameter inquiry is not a variable and cannot be an
! input item; n is not a component (C910, 9.4.2, 9.4.5)
subroutine read_into_type_param_inquiry()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(3)) :: x
    read *, x%n
end subroutine

! Invalid: m is not a type parameter of the declared type of x
! (C923, 9.4.5)
subroutine inquiry_of_nonexistent_param()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(3)) :: x
    print *, x%m
end subroutine

! Invalid: m is a type parameter only of the extension ext, not of the
! declared type base of the polymorphic x (C923, 9.4.5)
module inquiry_of_extension_param_m
    implicit none
    type :: base(n)
        integer, len :: n
        real :: a(n)
    end type
    type, extends(base) :: ext(m)
        integer, len :: m
        real :: b(m)
    end type
contains
    subroutine s(x)
        class(base(*)), intent(in) :: x
        print *, x%m
    end subroutine
end module

! Invalid: the base of a type parameter inquiry must be a designator, not a
! function reference (R916, 9.4.5)
module inquiry_on_function_reference_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
contains
    function f(m) result(r)
        integer, intent(in) :: m
        type(t(m)) :: r
        r%a = 0
    end function
    subroutine s()
        print *, f(3)%n
    end subroutine
end module

! Invalid: a type parameter inquiry is not a designator, so it cannot be
! the base of another type parameter inquiry; k is not a component
! (R916, C910, 9.4.5)
subroutine chained_type_param_inquiry()
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
    type(t(4, 3)) :: x
    print *, x%k%kind
end subroutine

! Invalid: the argument of the KIND intrinsic must be of intrinsic type, not
! a parameterized derived type (16.9.118; not a numbered constraint, but
! always detectable at compile time)
subroutine kind_intrinsic_on_pdt()
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
    type(t(4, 3)) :: x
    print *, kind(x)
end subroutine

! Invalid: the argument of the LEN intrinsic must be of type character, not
! a parameterized derived type (16.9.122; not a numbered constraint, but
! always detectable at compile time)
subroutine len_intrinsic_on_pdt()
    implicit none
    type :: t(n)
        integer, len :: n
        character(len=n) :: s
    end type
    type(t(3)) :: x
    print *, len(x)
end subroutine

!------------------------------------------------------------------------
! ALLOCATE (9.7.1)
!------------------------------------------------------------------------

! Invalid: the allocate-object is a dummy argument whose len type parameter
! is assumed, so the type-spec must use an asterisk for it, not a value
! (C939, 9.7.1.1)
module explicit_len_in_allocate_of_assumed_dummy_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
contains
    subroutine s(x)
        type(t(*)), allocatable, intent(inout) :: x
        allocate(t(3) :: x)
    end subroutine
end module

! Invalid: ALLOCATE of an object with a deferred len type parameter needs a
! type-spec, SOURCE= or MOLD= (C937, 9.7.1.1)
subroutine allocate_deferred_without_type_spec()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(:)), allocatable :: x
    allocate(x)
end subroutine

! Invalid: the kind type parameter in the ALLOCATE type-spec differs from
! the declared kind type parameter of the allocate-object (C940, 9.7.1.1)
subroutine allocate_kind_mismatch()
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
    type(t(4, :)), allocatable :: x
    allocate(t(8, 3) :: x)
end subroutine

! Invalid: an ALLOCATE statement with both a type-spec and SOURCE=
! (C949, 9.7.1.1)
subroutine allocate_type_spec_and_source()
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type(t(3)) :: y
    type(t(:)), allocatable :: x
    y%a = 1
    allocate(t(3) :: x, source=y)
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

!------------------------------------------------------------------------
! Assignment, pointer assignment and argument association (10.2, 15.5)
!------------------------------------------------------------------------

! Invalid: intrinsic assignment between objects whose kind type parameters
! differ; the kind type parameters must have the same values
! (10.2.1.2 (9); not a numbered constraint, but always detectable at compile
! time)
subroutine assignment_kind_mismatch()
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
    type(t(4, 3)) :: x
    type(t(8, 3)) :: y
    y%a = 1
    x = y
end subroutine

! Invalid: pointer assignment between objects whose kind type parameters
! differ (C1016, 10.2.2.2)
subroutine pointer_assignment_kind_mismatch()
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
    type(t(8, 3)), target :: x
    type(t(4, :)), pointer :: p
    x%a = 1
    p => x
end subroutine

! Invalid: an allocatable actual argument with a constant len type
! parameter is associated with an allocatable dummy argument whose len type
! parameter is deferred; the actual must defer the same type parameters
! (15.5.2.6; not a numbered constraint, but detectable at compile time with
! an explicit interface)
module deferred_len_dummy_mismatch_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
contains
    subroutine s(x)
        type(t(:)), allocatable, intent(inout) :: x
        allocate(t(3) :: x)
    end subroutine
    subroutine caller()
        type(t(3)), allocatable :: y
        call s(y)
    end subroutine
end module

! Invalid: a dummy argument of a procedure with BIND(C) is of a
! parameterized derived type, which is not interoperable (C1565, 15.6.2.1)
module bind_c_procedure_with_pdt_dummy_m
    implicit none
    type :: t(k)
        integer, kind :: k
        integer(k) :: i
    end type
contains
    subroutine s(x) bind(c)
        type(t(4)), intent(in) :: x
        print *, x%i
    end subroutine
end module

! Invalid: the specific procedures of a generic differ only in the value of
! a len type parameter, which does not take part in generic resolution, so
! they are not distinguishable (C1514, 15.4.3.4.5)
module generic_differs_only_in_len_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    interface show
        module procedure show3, show4
    end interface
contains
    subroutine show3(x)
        type(t(3)), intent(in) :: x
        print *, 'three', x%a
    end subroutine
    subroutine show4(x)
        type(t(4)), intent(in) :: x
        print *, 'four', x%a
    end subroutine
end module

!------------------------------------------------------------------------
! Type-bound procedures, final subroutines, defined I/O (7.5.5, 7.5.6, 12.6.4.8)
!------------------------------------------------------------------------

! Invalid: the passed-object dummy argument of a type-bound procedure has an
! explicit (not assumed) len type parameter (C765, 7.5.4.5)
module passed_object_with_explicit_len_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    contains
        procedure :: show
    end type
contains
    subroutine show(self)
        class(t(3)), intent(in) :: self
        print *, self%a
    end subroutine
end module

! Invalid: the passed-object dummy argument of a type-bound procedure has a
! deferred len type parameter and the ALLOCATABLE attribute (C765, 7.5.4.5)
module passed_object_allocatable_deferred_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    contains
        procedure :: show
    end type
contains
    subroutine show(self)
        class(t(:)), allocatable, intent(in) :: self
        print *, self%a
    end subroutine
end module

! Invalid: the passed-object dummy argument of a type-bound procedure has
! the POINTER attribute (C765, 7.5.4.5)
module passed_object_pointer_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    contains
        procedure :: show
    end type
contains
    subroutine show(self)
        class(t(*)), pointer, intent(in) :: self
        print *, self%a
    end subroutine
end module

! Invalid: the dummy argument of a final subroutine has an explicit (not
! assumed) len type parameter (C791, 7.5.6.1)
module final_with_explicit_len_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    contains
        final :: fin
    end type
contains
    subroutine fin(x)
        type(t(3)), intent(inout) :: x
        print *, 'finalizing', x%n
    end subroutine
end module

! Invalid: two final subroutines whose dummy arguments have the same kind
! type parameters and rank; len type parameters do not distinguish them
! (C793, 7.5.6.1)
module duplicate_finals_m
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    contains
        final :: fin_a, fin_b
    end type
contains
    subroutine fin_a(x)
        type(t(4, *)), intent(inout) :: x
        print *, 'fin_a', x%n
    end subroutine
    subroutine fin_b(x)
        type(t(k=4, n=*)), intent(inout) :: x
        print *, 'fin_b', x%n
    end subroutine
end module

! Invalid: the dtv argument of a defined input/output procedure has an
! explicit (not assumed) len type parameter (C1237, 12.6.4.8.2)
module dtio_with_explicit_len_m
    implicit none
    type :: t(n)
        integer, len :: n
        integer :: a(n)
    end type
    interface write(formatted)
        module procedure wr
    end interface
contains
    subroutine wr(dtv, unit, iotype, v_list, iostat, iomsg)
        class(t(3)), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write(unit, '(*(i0,1x))', iostat=iostat, iomsg=iomsg) dtv%a
    end subroutine
end module

!------------------------------------------------------------------------
! Type extension (7.5.7)
!------------------------------------------------------------------------

! Invalid: an extended type declares a type parameter with the same name as
! a type parameter of its parent type (19.3.1, 7.5.7.2 NOTE 3; not a numbered
! constraint, but a scope rule a processor must detect, 4.2 (6))
subroutine extension_redeclares_parent_param()
    implicit none
    type :: base(n)
        integer, len :: n
        real :: a(n)
    end type
    type, extends(base) :: ext(n)
        integer, len :: n
        real :: b(n)
    end type
end subroutine

!------------------------------------------------------------------------
! SELECT TYPE (11.1.11)
!------------------------------------------------------------------------

! Invalid: a TYPE IS type guard gives an explicit value for a len type
! parameter; every len type parameter must be assumed (C1165, 11.1.11.1)
module type_guard_with_explicit_len_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
contains
    subroutine s(x)
        class(t(*)), intent(in) :: x
        select type (x)
        type is (t(3))
            print *, x%a
        end select
    end subroutine
end module

! Invalid: an asterisk for a kind type parameter in a type guard; the kind
! value must be a constant expression (C701, 7.2)
module type_guard_with_asterisk_kind_m
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
contains
    subroutine s(x)
        class(*), intent(in) :: x
        select type (x)
        type is (t(*, *))
            print *, x%n
        end select
    end subroutine
end module

! Invalid: the type in a TYPE IS type guard is not an extension of the
! declared type of the selector (C1167, 11.1.11.1)
module type_guard_not_an_extension_m
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    type :: u(n)
        integer, len :: n
        real :: b(n)
    end type
contains
    subroutine s(x)
        class(t(*)), intent(in) :: x
        select type (x)
        type is (u(*))
            print *, x%b
        end select
    end subroutine
end module

! Invalid: two TYPE IS type guards specify the same type and kind type
! parameter values; they differ only in how the len parameter is written
! (C1168, 11.1.11.1)
module duplicate_type_guards_m
    implicit none
    type :: t(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
    end type
contains
    subroutine s(x)
        class(*), intent(in) :: x
        select type (x)
        type is (t(4, *))
            print *, 'first'
        type is (t(k=4, n=*))
            print *, 'second'
        end select
    end subroutine
end module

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

!------------------------------------------------------------------------
! Main program (10.1.11)
!------------------------------------------------------------------------

! Invalid: in a main program a specification expression must be a
! constant expression; the len value m is a local variable, which is not a
! restricted expression (C704, C1011, 10.1.11)
program continue_compilation_pdt_len
    implicit none
    type :: t(n)
        integer, len :: n
        real :: a(n)
    end type
    integer :: m
    type(t(m)) :: x
    m = 3
    print *, x%n
end program
