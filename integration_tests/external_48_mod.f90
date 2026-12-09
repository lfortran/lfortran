! Cross-TU module struct globals with scalar allocatable members, mixed
! fixed-length character + scalar allocatable members, and a bind(c) struct
! with an array component (#17288).
module external_48_mod
    use iso_c_binding, only: c_int
    implicit none

    type :: box_t
        integer, allocatable :: x
    end type

    type :: labeled_box_t
        character(len=4) :: tag = "init"
        integer, allocatable :: val
    end type

    type, bind(c) :: c_arr_t
        integer(c_int) :: a(4)
    end type

    type(box_t) :: box_g
    type(labeled_box_t) :: lbox_g
    type(c_arr_t), bind(c) :: cg
end module external_48_mod
