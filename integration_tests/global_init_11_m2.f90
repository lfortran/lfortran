! Dependent module linked BEFORE `global_init_11_m1`. Its startup initializer
! invokes `global_init_11_m1`'s initializer first, which must run `m1`'s
! guarded struct-member setup before `m1`'s runtime initialization so that
! `m1.o`'s own static constructor does not later overwrite `items%tag` with
! the component default `"def!"`.
module global_init_11_m2
    use global_init_11_m1
    implicit none

    type(tagged_t), pointer :: p_item => items(1)
    type(tagged_t) :: items2(2) = tagged_t(22, "sub2")
    integer :: vals2(300) = 13

contains

    subroutine global_init_11_check(step)
        integer, intent(in) :: step

        if (step == 1) then
            if (.not. associated(p_item, items(1))) error stop 1
            if (items(1)%id /= 11 .or. items(2)%id /= 11) error stop 2
            if (items(1)%tag /= "init" .or. items(2)%tag /= "init") error stop 3
            if (p_item%id /= 11 .or. p_item%tag /= "init") error stop 4
            if (items2(1)%id /= 22 .or. items2(2)%tag /= "sub2") error stop 5
            if (any(vals /= 7)) error stop 6
            if (any(vals2 /= 13)) error stop 7

            items(1)%tag = "mut!"
            vals(1) = 99
            vals2(1) = 88
        else
            if (p_item%tag /= "mut!" .or. items(2)%tag /= "init") error stop 8
            if (vals(1) /= 99 .or. vals(300) /= 7) error stop 9
            if (vals2(1) /= 88 .or. vals2(300) /= 13) error stop 10
        end if
    end subroutine global_init_11_check

end module global_init_11_m2
