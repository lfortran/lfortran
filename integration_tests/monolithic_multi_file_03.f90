submodule (mmf03_mod:mmf03_sm1) mmf03_sm2
    implicit none
contains
    module procedure sm2_val
        r = x * 2 + base_offset + sm1_bias
    end procedure sm2_val
end submodule mmf03_sm2
