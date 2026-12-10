module derived_types_269_m2
    implicit none
contains
    subroutine fill(a)
        use derived_types_269_m1, only: sentinel, assignment(=)
        integer, intent(out) :: a(3)
        a = sentinel
    end subroutine
end module
