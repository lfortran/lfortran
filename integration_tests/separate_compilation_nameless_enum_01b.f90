module separate_compilation_nameless_enum_01b
    implicit none
    enum, bind(c)
        enumerator :: red = 100, blue = 30
    end enum
end module separate_compilation_nameless_enum_01b
