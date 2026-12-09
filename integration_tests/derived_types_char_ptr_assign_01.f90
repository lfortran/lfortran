module derived_types_char_ptr_assign_01_m
    implicit none
    type :: key_t
        character(len=:), pointer :: tgt => null()
    end type
    type :: outer_t
        type(key_t) :: inner
    end type
    type :: fixed_ptr_t
        character(len=16), pointer :: tgt => null()
    end type
    type :: alloc_comp_t
        character(len=:), allocatable :: str
        character(len=16) :: fixed
    end type
contains
    subroutine set_dummy(p, v)
        character(len=:), pointer :: p
        character(len=*), intent(in) :: v
        p = v
    end subroutine

    subroutine set_component(key, v)
        type(key_t), intent(inout) :: key
        character(len=*), intent(in) :: v
        key%tgt = v
    end subroutine
end module

program derived_types_char_ptr_assign_01
    use derived_types_char_ptr_assign_01_m
    implicit none
    character(len=16), target :: saved_form = "quadratic"
    character(len=16), target :: form
    character(len=:), allocatable, target :: alloc_form
    character(len=:), pointer :: p
    type(key_t) :: key, keys(2)
    type(outer_t) :: outer
    type(fixed_ptr_t) :: fkey
    type(alloc_comp_t) :: acomp

    ! 1. Static/SAVE target associated with deferred-length pointer component
    key%tgt => saved_form
    call set_component(key, "linear")
    if (len(key%tgt) /= 16) error stop "saved target len changed"
    if (saved_form /= "linear          ") error stop "saved target not blank-padded"
    if (.not. associated(key%tgt, saved_form)) error stop "saved target association changed"

    ! 2. Compare local pointer, pointer dummy, and pointer component
    form = "quadratic"
    p => form
    p = "linear"
    if (len(p) /= 16 .or. form /= "linear          ") error stop "local pointer"

    form = "quadratic"
    call set_dummy(p, "linear")
    if (len(p) /= 16 .or. form /= "linear          ") error stop "pointer dummy"

    form = "quadratic"
    key%tgt => form
    call set_component(key, "linear")
    if (len(key%tgt) /= 16 .or. form /= "linear          ") error stop "pointer component"
    if (.not. associated(key%tgt, form)) error stop "pointer component association"

    ! 3. Longer RHS truncates to target length
    form = "quadratic"
    key%tgt => form
    call set_component(key, "0123456789abcdefXYZ")
    if (len(key%tgt) /= 16 .or. form /= "0123456789abcdef") error stop "truncation"
    if (.not. associated(key%tgt, form)) error stop "truncation association"

    ! 4. Empty RHS fills target with blanks
    form = "quadratic"
    key%tgt => form
    call set_component(key, "")
    if (len(key%tgt) /= 16 .or. form /= "                ") error stop "empty rhs"

    ! 5. Nested struct and array of structs
    form = "quadratic"
    outer%inner%tgt => form
    outer%inner%tgt = "nested"
    if (len(outer%inner%tgt) /= 16 .or. form /= "nested          ") error stop "nested"

    form = "quadratic"
    keys(2)%tgt => form
    keys(2)%tgt = "arrstruct"
    if (len(keys(2)%tgt) /= 16 .or. form /= "arrstruct       ") error stop "array of structs"

    ! 6. Allocatable target must not be reallocated or resized through pointer component
    alloc_form = "quadratic1234567"
    key%tgt => alloc_form
    call set_component(key, "short")
    if (len(key%tgt) /= 16 .or. len(alloc_form) /= 16) error stop "alloc target len changed"
    if (alloc_form /= "short           ") error stop "alloc target not blank-padded"
    if (.not. associated(key%tgt, alloc_form)) error stop "alloc target association changed"

    ! 7. Substring target
    form = "0123456789abcdef"
    key%tgt => form(5:12)
    call set_component(key, "hi")
    if (len(key%tgt) /= 8 .or. form /= "0123hi      cdef") error stop "substring target"

    ! 8. Overlapping self-assignment
    form = "quadratic"
    key%tgt => form
    key%tgt = key%tgt(2:5)
    if (len(key%tgt) /= 16 .or. form /= "uadr            ") error stop "self substring"
    key%tgt = form
    if (len(key%tgt) /= 16 .or. form /= "uadr            ") error stop "self alias"

    ! 9. Fixed-length pointer component
    form = "quadratic"
    fkey%tgt => form
    fkey%tgt = "fixed"
    if (len(fkey%tgt) /= 16 .or. form /= "fixed           ") error stop "fixed ptr comp"
    if (.not. associated(fkey%tgt, form)) error stop "fixed ptr comp association"

    ! 10. Allocatable and plain fixed-length components still behave as expected
    acomp%str = "quadratic"
    if (len(acomp%str) /= 9 .or. acomp%str /= "quadratic") error stop "alloc comp init"
    acomp%str = "linear"
    if (len(acomp%str) /= 6 .or. acomp%str /= "linear") error stop "alloc comp realloc"
    acomp%fixed = "plain"
    if (len(acomp%fixed) /= 16 .or. acomp%fixed /= "plain           ") error stop "plain comp"

    print *, "ok"
end program
