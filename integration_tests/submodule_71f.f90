submodule (submodule_71_m:sub_b) b_pass
  implicit none
contains
  module procedure pass_init
    res = 20
  end procedure
  module procedure pass_val
    v = 2
  end procedure
end submodule
