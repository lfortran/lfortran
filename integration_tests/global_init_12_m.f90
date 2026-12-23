! Separately compiled module with runtime-initialized globals tested under
! --separate-compilation --all-mangling --mangle-underscore: UniqueSymbolVisitor
! must update Module::m_global_init and TranslationUnit::m_global_init.
module global_init_12_m
    implicit none

    type :: rec_t
        character(len=4) :: label = "none"
    end type

    integer :: ai(257) = 5
    type(rec_t) :: recs(2) = rec_t("ok12")
end module global_init_12_m
