module m
interface choose
module procedure work_alt,quiet
end interface
contains
subroutine work(x)
integer, intent(in) :: x(3), y(3)
return
entry work_alt(y)
!$fort observe(y)
end subroutine
subroutine quiet(q)
real, intent(in) :: q(3)
end subroutine
subroutine run(t)
real, intent(in) :: t(3)
call choose(t)
end subroutine
subroutine forward(s)
integer, intent(in) :: s(3)
call choose(s)
end subroutine
subroutine test()
procedure(quiet), pointer :: p
external :: z
p => run
p => z
end subroutine
end module
