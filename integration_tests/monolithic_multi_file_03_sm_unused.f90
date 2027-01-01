submodule (mmf03_mod) mmf03_sm_unused
    implicit none
contains
    module procedure unused_val
        r = x - 99
    end procedure unused_val
end submodule mmf03_sm_unused
