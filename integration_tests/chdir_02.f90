program chdir_02
    implicit none
    integer :: rcode
    rcode = chdir(".")
    if (rcode /= 0) error stop
    rcode = chdir("/nonexistent_dir_lfortran_test_xyz")
    if (rcode == 0) error stop
    rcode = system("exit 0")
    if (rcode /= 0) error stop
    print *, "ok"
end program chdir_02
