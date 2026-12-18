subroutine separate_compilation_88_ext_bump(r)
use separate_compilation_88_types, only: run_t
implicit none
type(run_t), intent(inout) :: r
r%n = r%n + 1
end subroutine separate_compilation_88_ext_bump
