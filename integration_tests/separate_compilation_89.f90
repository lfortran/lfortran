program separate_compilation_89
    use separate_compilation_89_mod, only: alloc_type, final_type, &
        make_alloc_type, final_count
    implicit none

    type(alloc_type) :: a1, a2
    type(final_type) :: f1, f2
    integer :: vals(3), cells(2)
    character(len=8) :: names(2)

    vals = [10, 20, 30]
    a1 = make_alloc_type(vals)
    if (a1%val /= 61) error stop 1
    if (.not. allocated(a1%items)) error stop 2
    if (any(a1%items /= [10, 20, 30])) error stop 3

    a2 = make_alloc_type(vals)
    if (a2%val /= 62) error stop 4

    names = ['mesh_a  ', 'mesh_b  ']
    cells = [4, 8]
    f1 = final_type(5, names=names, cells=cells)
    if (f1%val /= 16) error stop 5
    if (f1%n_names /= 2) error stop 6
    if (.not. allocated(f1%edge_cells)) error stop 7
    if (any(f1%edge_cells /= [4, 8])) error stop 8

    f2 = final_type(5)
    if (f2%val /= 17) error stop 9
    if (f2%n_names /= 0) error stop 10
    if (allocated(f2%edge_cells)) error stop 11
    if (final_count == 0) error stop 12

    print *, "ok"
end program separate_compilation_89
