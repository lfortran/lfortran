module file_unformatted_derived_type_array_02_io
    ! Intentionally import only marker_t and ext_run_t (not run_t or meta_t)
    ! to exercise ExternalSymbol creation for transitive/nested/parent components
    ! during separate compilation.
    use file_unformatted_derived_type_array_02_types, only: marker_t, ext_run_t
    implicit none
contains

    subroutine write_marker_section(u, marker, n)
        integer, intent(in) :: u, n
        type(marker_t), intent(in) :: marker
        write(u) marker%runs(1:n)
    end subroutine write_marker_section

    subroutine read_marker_section(u, marker, n)
        integer, intent(in) :: u, n
        type(marker_t), intent(inout) :: marker
        read(u) marker%runs(1:n)
    end subroutine read_marker_section

    subroutine write_marker_whole(u, marker)
        integer, intent(in) :: u
        type(marker_t), intent(in) :: marker
        write(u) marker%fixed_runs
    end subroutine write_marker_whole

    subroutine read_marker_whole(u, marker)
        integer, intent(in) :: u
        type(marker_t), intent(inout) :: marker
        read(u) marker%fixed_runs
    end subroutine read_marker_whole

    subroutine write_ext_runs(u, arr)
        integer, intent(in) :: u
        type(ext_run_t), intent(in) :: arr(:)
        write(u) arr
    end subroutine write_ext_runs

    subroutine read_ext_runs(u, arr)
        integer, intent(in) :: u
        type(ext_run_t), intent(inout) :: arr(:)
        read(u) arr
    end subroutine read_ext_runs

end module file_unformatted_derived_type_array_02_io
