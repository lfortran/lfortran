! A type declaration with POINTER and `procedure() :: f` declare a procedure
! pointer, but not with a result that needs an explicit interface, and no
! attribute or type may be given twice.
subroutine class_result()
    class(*), pointer :: f
    procedure() :: f
end subroutine

subroutine deferred_length_result()
    procedure() :: f
    character(:), pointer :: f
end subroutine

subroutine array_result()
    real, pointer :: f(:)
    procedure() :: f
end subroutine

subroutine pointer_twice()
    procedure(), pointer :: f
    real, pointer :: f
end subroutine

subroutine type_twice()
    real, pointer :: f
    procedure() :: f
    integer :: f
end subroutine

subroutine data_target()
    real, target, save :: x
    real, pointer :: f => x
    procedure() :: f
end subroutine

subroutine save_statement()
    procedure() :: f
    save :: f
end subroutine

subroutine save_twice()
    real, pointer, save :: f
    procedure(), save :: f
end subroutine

subroutine optional_twice(f)
    procedure(), pointer, optional :: f
    real, optional :: f
end subroutine
