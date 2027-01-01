submodule (mmf03_mod) mmf03_sm1
    implicit none
    integer :: sm1_bias = 10
contains
    module procedure sm1_val
        r = x + base_offset + sm1_bias
    end procedure sm1_val
end submodule mmf03_sm1
