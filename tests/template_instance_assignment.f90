! The left side of an assignment can be a reference to a template instance
program template_instance_assignment
f{integer}(1) = 2
where (m) h{integer}(1) = 4
forall (i = 1:2) h{integer}(i) = 5
end program
