submodule(submodule_75_mod) submodule_75_submod
    implicit none
contains
    module procedure scale_by_member
        y = 2.0 * x
    end procedure scale_by_member

    module procedure scale_by_mod_var
        y = 3.0 * x
    end procedure scale_by_mod_var
end submodule submodule_75_submod
