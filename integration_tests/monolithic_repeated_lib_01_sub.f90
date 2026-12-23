submodule (monolithic_repeated_lib_01_mod) monolithic_repeated_lib_01_sub
    implicit none
contains
    module procedure mrl01_twice
        mrl01_twice = mrl01_add(i, i)
    end procedure mrl01_twice
end submodule monolithic_repeated_lib_01_sub
