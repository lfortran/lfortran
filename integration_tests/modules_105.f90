program modules_105
    use modules_105_m2, only: parser_t
    use modules_105_m3, only: init_parser
    implicit none
    type(parser_t) :: p
    call init_parser(p, 42)
    if (p%buf%val /= 42) error stop
    print *, p%buf%val
end program modules_105
