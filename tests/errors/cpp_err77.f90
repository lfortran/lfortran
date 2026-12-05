! A missing parameter after a comma in a #define is reported (#19809)
#define F(a,) x
program cpp_err77
print *, 1
end program
