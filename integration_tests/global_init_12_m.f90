! Separately compiled module with runtime-initialized globals tested under
! --separate-compilation --all-mangling --mangle-underscore: UniqueSymbolVisitor
! must update Module::m_global_init and TranslationUnit::m_global_init.
module global_init_12_m
    implicit none

    integer :: ai(257) = 5
    real(8) :: ar8(300) = 1.25d0
end module global_init_12_m
