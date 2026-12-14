module optional_block_nested_01_mod
    implicit none
contains
    integer function my_cb(x)
        integer, intent(in), optional :: x
        if (present(x)) then
            my_cb = x + 10
        else
            my_cb = 1
        end if
    end function

    subroutine run_cb(cb, res)
        interface
            integer function cb(x)
                integer, intent(in), optional :: x
            end function
        end interface
        integer, intent(out) :: res
        res = cb() + cb(5)
    end subroutine
end module

program optional_block_nested_01
    use optional_block_nested_01_mod, only: my_cb, run_cb
    implicit none
    integer :: r
    block
        abstract interface
            subroutine sub_iface(cb, res)
                interface
                    integer function cb(x)
                        integer, intent(in), optional :: x
                    end function
                end interface
                integer, intent(out) :: res
            end subroutine
        end interface
        procedure(sub_iface), pointer :: p
        p => run_cb
        call p(my_cb, r)
        print *, r
        if (r /= 16) error stop
    end block
end program
