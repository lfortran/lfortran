module lfortran_intrinsic_custom
implicit none

interface  newunit
    procedure :: newunit_int_1
    procedure :: newunit_int_2
    procedure :: newunit_int_4
    procedure :: newunit_int_8
end interface 

contains
    function get_valid_newunit() result(unit)
        integer, parameter :: LUN_MIN=-1000, LUN_MAX=-10
        logical :: opened
        integer(4) :: lun 
        integer(4) :: unit ! no need for kind 8, we have limit of 1000 for now.
        do lun=LUN_MAX,LUN_MIN,-1
            inquire(unit=lun,opened=opened)
            if (.not. opened) then
                unit = lun
                return
            end if
        end do
        print *, "All unit numbers are utilized"
        error stop
    end function

    subroutine newunit_int_1(unit)
        implicit none
        integer(1), intent(out) :: unit
        integer(4) :: valid_unit
        valid_unit = get_valid_newunit()
        if(valid_unit < -128) then
            print *, "integer(KIND=1) & 
            &is has small limit. Use larger kind for the unit number"
            error stop
        end if
        unit =  INT(valid_unit,1)
    end subroutine newunit_int_1

    subroutine newunit_int_2(unit)
        implicit none
        integer(2), intent(out) :: unit
        unit =  INT(get_valid_newunit(),2)
    end subroutine newunit_int_2

    subroutine newunit_int_4(unit)
        implicit none
        integer(4), intent(out) :: unit
        unit =  INT(get_valid_newunit(),4)
    end subroutine newunit_int_4

    subroutine newunit_int_8(unit)
        implicit none
        integer(8), intent(out) :: unit
        unit =  INT(get_valid_newunit(),8)
    end subroutine newunit_int_8

    ! The unit through which the child READ statements of a defined input
    ! procedure read the records of the internal file of their parent READ
    ! (F2023 12.6.4.8.3): a temporary file that holds a copy of them, until
    ! `dtio_internal_read_end`. The internal file is `record`.
    subroutine dtio_internal_read_begin_scalar(unit, record)
        integer(4), intent(out) :: unit
        character(len=*), intent(in) :: record
        call dtio_internal_read_connect(unit)
        write(unit, '(a)') record
        call dtio_internal_read_rewind(unit)
    end subroutine dtio_internal_read_begin_scalar

    ! As `dtio_internal_read_begin_scalar`, for the internal file `records`,
    ! an array whose elements are its records.
    subroutine dtio_internal_read_begin_array(unit, records)
        integer(4), intent(out) :: unit
        character(len=*), intent(in) :: records(:)
        integer :: i
        call dtio_internal_read_connect(unit)
        do i = 1, size(records)
            write(unit, '(a)') records(i)
        end do
        call dtio_internal_read_rewind(unit)
    end subroutine dtio_internal_read_begin_array

    subroutine dtio_internal_read_connect(unit)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(out) :: unit
        interface
            subroutine c_dtio_internal_read_connect(unit) &
                    bind(c, name="_lfortran_dtio_internal_read_connect")
                import :: c_int32_t
                integer(c_int32_t), intent(out) :: unit
            end subroutine
        end interface
        call c_dtio_internal_read_connect(unit)
    end subroutine dtio_internal_read_connect

    subroutine dtio_internal_read_rewind(unit)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(in) :: unit
        interface
            subroutine c_dtio_internal_read_rewind(unit) &
                    bind(c, name="_lfortran_dtio_internal_read_rewind")
                import :: c_int32_t
                integer(c_int32_t), intent(in) :: unit
            end subroutine
        end interface
        call c_dtio_internal_read_rewind(unit)
    end subroutine dtio_internal_read_rewind

    subroutine dtio_internal_read_end(unit)
        integer(4), intent(in) :: unit
        close(unit)
    end subroutine dtio_internal_read_end

    ! Skips leading blanks (including blank records) on `unit` before a
    ! list-directed defined input procedure is called (F2023 13.10.3.1).
    subroutine dtio_list_directed_skip_blanks(unit, iostat, report_flags)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(in) :: unit
        integer(4), intent(out) :: iostat
        integer(4), intent(in) :: report_flags
        interface
            subroutine c_dtio_list_directed_skip_blanks(unit, iostat, report_flags) &
                    bind(c, name="_lfortran_dtio_list_directed_skip_blanks")
                import :: c_int32_t
                integer(c_int32_t), intent(in) :: unit
                integer(c_int32_t), intent(out) :: iostat
                integer(c_int32_t), intent(in) :: report_flags
            end subroutine
        end interface
        call c_dtio_list_directed_skip_blanks(unit, iostat, report_flags)
    end subroutine dtio_list_directed_skip_blanks

    ! Enters child I/O mode on `unit` before a defined READ(formatted)
    ! procedure so child formatted READs are processed as nonadvancing
    ! (F2018 12.6.4.8.3).
    subroutine dtio_formatted_read_begin(unit)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(in) :: unit
        interface
            subroutine c_dtio_formatted_read_begin(unit) &
                    bind(c, name="_lfortran_dtio_formatted_read_begin")
                import :: c_int32_t
                integer(c_int32_t), intent(in) :: unit
            end subroutine
        end interface
        call c_dtio_formatted_read_begin(unit)
    end subroutine dtio_formatted_read_begin

    ! Leaves child I/O mode on `unit` after a defined READ(formatted)
    ! procedure and finishes the parent record when advancing.
    subroutine dtio_formatted_read_end(unit, advance_no)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(in) :: unit
        integer(4), intent(in) :: advance_no
        interface
            subroutine c_dtio_formatted_read_end(unit, advance_no) &
                    bind(c, name="_lfortran_dtio_formatted_read_end")
                import :: c_int32_t
                integer(c_int32_t), intent(in) :: unit
                integer(c_int32_t), intent(in) :: advance_no
            end subroutine
        end interface
        call c_dtio_formatted_read_end(unit, advance_no)
    end subroutine dtio_formatted_read_end

    ! Enters child I/O mode on `unit` before a defined READ(unformatted)
    ! procedure so child READs share the parent's sequential unformatted record.
    subroutine dtio_unformatted_read_begin(unit)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(in) :: unit
        interface
            subroutine c_dtio_unformatted_read_begin(unit) &
                    bind(c, name="_lfortran_dtio_unformatted_read_begin")
                import :: c_int32_t
                integer(c_int32_t), intent(in) :: unit
            end subroutine
        end interface
        call c_dtio_unformatted_read_begin(unit)
    end subroutine dtio_unformatted_read_begin

    ! Leaves child I/O mode on `unit` after a defined READ(unformatted)
    ! procedure and finalizes any open sequential unformatted record.
    subroutine dtio_unformatted_read_end(unit, iostat, has_iostat)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(in) :: unit
        integer(4), intent(inout) :: iostat
        integer(4), intent(in) :: has_iostat
        interface
            subroutine c_dtio_unformatted_read_end(unit, iostat, has_iostat) &
                    bind(c, name="_lfortran_dtio_unformatted_read_end")
                import :: c_int32_t
                integer(c_int32_t), intent(in) :: unit
                integer(c_int32_t), intent(inout) :: iostat
                integer(c_int32_t), intent(in) :: has_iostat
            end subroutine
        end interface
        call c_dtio_unformatted_read_end(unit, iostat, has_iostat)
    end subroutine dtio_unformatted_read_end

    ! Enters child I/O mode on `unit` before a multi-item unformatted DTIO
    ! WRITE so all DTIO and non-DTIO items share one sequential record.
    subroutine dtio_unformatted_write_begin(unit)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(in) :: unit
        interface
            subroutine c_dtio_unformatted_write_begin(unit) &
                    bind(c, name="_lfortran_dtio_unformatted_write_begin")
                import :: c_int32_t
                integer(c_int32_t), intent(in) :: unit
            end subroutine
        end interface
        call c_dtio_unformatted_write_begin(unit)
    end subroutine dtio_unformatted_write_begin

    ! Leaves child I/O mode on `unit` after a multi-item unformatted DTIO
    ! WRITE and flushes or discards the buffered sequential record.
    subroutine dtio_unformatted_write_end(unit, iostat)
        use iso_c_binding, only: c_int32_t
        integer(4), intent(in) :: unit
        integer(4), intent(in) :: iostat
        interface
            subroutine c_dtio_unformatted_write_end(unit, iostat) &
                    bind(c, name="_lfortran_dtio_unformatted_write_end")
                import :: c_int32_t
                integer(c_int32_t), intent(in) :: unit
                integer(c_int32_t), intent(in) :: iostat
            end subroutine
        end interface
        call c_dtio_unformatted_write_end(unit, iostat)
    end subroutine dtio_unformatted_write_end

end module
