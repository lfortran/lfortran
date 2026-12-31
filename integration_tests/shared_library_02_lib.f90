subroutine shared_library_02_check(changed)
    use shared_library_02_mod
    implicit none
    integer, intent(in) :: changed
    if (any(d(:2) /= changed) .or. any(d(3:) /= 3 + changed)) error stop 1
end subroutine
