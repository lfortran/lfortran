module openmp_131_m
    implicit none
    interface
        module subroutine add_one(x)
            real, intent(inout) :: x(100)
        end subroutine add_one
    end interface
end module openmp_131_m
