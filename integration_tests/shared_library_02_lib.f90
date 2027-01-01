subroutine shared_library_02_check(changed)
    use shared_library_02_mod
    implicit none
    integer, intent(in) :: changed
    if (any(x%k /= 7 + changed)) error stop 1
    if (x(1)%s /= "abc" .or. x(2)%s /= "abc") error stop 2
    if (y%k /= 4 .or. y%s /= "dflt") error stop 3
    if (any(a /= 5 + changed)) error stop 4
    if (any(d(:2) /= changed) .or. any(d(3:) /= 3 + changed)) error stop 5
end subroutine
