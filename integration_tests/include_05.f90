module include_05_mod
    implicit none
	include "vals.inc"
end module include_05_mod

program include_05
    use include_05_mod
    implicit none
    integer :: z
    z = x + y
    print *, z
    if (z /= 52) error stop
end program include_05
