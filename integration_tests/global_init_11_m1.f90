! Base module with both a derived-type array needing struct-member setup
! (default character component) and runtime initialization, plus a large
! scalar-broadcast array. Compiled separately and linked AFTER the dependent
! module `global_init_11_m2` to verify cross-TU initialization order and
! run-once guarded struct member setup.
module global_init_11_m1
    implicit none

    type :: tagged_t
        integer :: id = -1
        character(len=4) :: tag = "def!"
    end type

    type(tagged_t), target :: items(2) = tagged_t(11, "init")
    integer, target :: vals(300) = 7
end module global_init_11_m1
