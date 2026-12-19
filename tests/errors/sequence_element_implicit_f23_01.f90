! An element of an assumed-shape array is not sequence associated with an
! explicit-shape dummy argument. --legacy-array-sections accepts it with a
! warning through an implicit interface (here, to a procedure defined in the
! same file); --std=f23 enables only standard sequence association (#20718)
! and rejects it.
subroutine s(a)
    implicit none
    real, intent(inout) :: a(2)
    a = 5
end subroutine s

subroutine t(b)
    implicit none
    real, intent(inout) :: b(:)
    call s(b(2))
end subroutine t
