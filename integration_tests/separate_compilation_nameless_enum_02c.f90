submodule (separate_compilation_nameless_enum_02_a) ne02_sub
    use separate_compilation_nameless_enum_02_a_ne02_sub, only: red_ab => red, green
    implicit none
    enum, bind(c)
        enumerator :: red = 999
    end enum
end submodule ne02_sub
