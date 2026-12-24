integer function msl05_twice() result(r)
    implicit none
    interface
        integer function msl05_value()
        end function msl05_value
    end interface
    r = 2*msl05_value()
end function msl05_twice
