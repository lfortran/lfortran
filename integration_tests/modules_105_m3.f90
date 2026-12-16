module modules_105_m3
    use modules_105_m2, only: parser_t
    implicit none
contains
    subroutine init_parser(p, v)
        type(parser_t), intent(inout) :: p
        integer, intent(in) :: v
        p%buf%val = v
    end subroutine init_parser
end module modules_105_m3
