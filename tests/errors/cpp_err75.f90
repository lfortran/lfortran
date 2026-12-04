! A duplicate parameter in a #define is reported (#19809)
#define F(a,a) a
program cpp_err75
print *, F(1, 2)
end program
