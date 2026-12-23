module separate_compilation_89_mod
    implicit none

    integer :: final_count = 0

    type :: alloc_type
        integer :: val = 0
        integer, allocatable :: items(:)
    end type alloc_type

    type :: final_type
        integer :: val = 10
        integer :: n_names = 0
        integer, allocatable :: edge_cells(:)
    contains
        final :: finalize_final_type
    end type final_type

    interface final_type
        module procedure final_type_constructor
    end interface final_type

contains

    subroutine finalize_final_type(self)
        type(final_type), intent(inout) :: self
        final_count = final_count + 1
    end subroutine finalize_final_type

    function make_alloc_type(arr) result(self)
        integer, intent(in) :: arr(:)
        type(alloc_type) :: self
        integer, save :: calls = 0

        calls = calls + 1
        self%val = sum(arr) + calls
        allocate(self%items(size(arr)))
        self%items = arr
    end function make_alloc_type

    function final_type_constructor(base, names, cells) result(self)
        integer, intent(in) :: base
        character(len=8), optional, intent(in) :: names(:)
        integer, optional, intent(in) :: cells(:)
        type(final_type) :: self
        integer, save :: calls = 0

        calls = calls + 1
        self%val = self%val + base + calls
        if (present(names)) then
            self%n_names = size(names)
        end if
        if (present(cells)) then
            allocate(self%edge_cells(size(cells)))
            self%edge_cells = cells
        end if
    end function final_type_constructor

end module separate_compilation_89_mod
