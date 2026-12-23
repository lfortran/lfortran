! Separately compiled module with runtime-initialized globals tested under
! --separate-compilation --apply-fortran-mangling: UniqueSymbolVisitor must
! update TranslationUnit::m_global_init and Module::m_global_init and keep
! cross-TU initializer link names consistent.
module global_init_10_m
    implicit none

    type :: item_t
        character(len=4) :: tag = "def!"
    end type

    integer :: ai(257) = 1
    real(8) :: ar8(300) = 2.5d0
    type(item_t) :: items(2) = item_t("ok10")
end module global_init_10_m
