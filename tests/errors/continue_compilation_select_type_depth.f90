program continue_compilation_select_type_depth
    implicit none
    integer :: x
    x = 1
    select type (x)
    type is (integer)
        print *, x
    end select
    exit foo
end program
