integer function msl02_driver() result(r)
    implicit none
    interface
        integer function msl02_handler()
        end function msl02_handler
    end interface
    r = 10 + msl02_handler()
end function msl02_driver
