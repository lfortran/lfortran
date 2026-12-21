! An external procedure before a module in the same file, accessing a
! component of a component imports its type: the module file of the module
! that follows must not reference that import (#20603).
subroutine separate_compilation_88_show(h)
use separate_compilation_88_types, only: holder_t
implicit none
type(holder_t), intent(in) :: h
print '(a,i0)', 'n = ', h%r%n
end subroutine separate_compilation_88_show

module separate_compilation_88_user
implicit none
contains
    subroutine bump(h)
    use separate_compilation_88_types, only: holder_t
    type(holder_t), intent(inout) :: h
    call separate_compilation_88_ext_bump(h%r)
    end subroutine bump
end module separate_compilation_88_user
