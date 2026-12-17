program separate_compilation_88
use separate_compilation_88_types, only: holder_t
use separate_compilation_88_user, only: bump
implicit none
type(holder_t) :: h
call bump(h)
call bump(h)
call separate_compilation_88_show(h)
if (h%r%n /= 2) error stop
end program separate_compilation_88
