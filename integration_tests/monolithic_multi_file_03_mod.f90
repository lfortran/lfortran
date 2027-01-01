module mmf03_mod
    implicit none
    integer :: base_offset = 2
    interface
        module integer function sm1_val(x) result(r)
            integer, intent(in) :: x
        end function sm1_val

        module integer function sm2_val(x) result(r)
            integer, intent(in) :: x
        end function sm2_val

        module integer function unused_val(x) result(r)
            integer, intent(in) :: x
        end function unused_val
    end interface
end module mmf03_mod
