! Attributes that `procedure(real) :: f` and `procedure() :: f` must not have
! for an external procedure: both give the EXTERNAL attribute already.
subroutine external_attribute()
    procedure(real), external :: f
end subroutine

subroutine external_statement()
    procedure(real) :: f
    external :: f
end subroutine

subroutine external_statement_first()
    external :: f
    procedure(real) :: f
end subroutine

subroutine save_attribute()
    procedure(real), save :: f
end subroutine

subroutine initialization()
    procedure(real) :: f => null()
end subroutine

subroutine bind_c_type()
    procedure(real), bind(c, name="g") :: f
end subroutine

subroutine bind_c_no_interface()
    procedure(), bind(c) :: f
end subroutine
