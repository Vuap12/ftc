module m
use api
contains
subroutine work(x)
integer, intent(in) :: x(3), y(3)
return
entry work_alt(y)
!$fort observe(y)
end subroutine
subroutine choose(z)
integer, intent(in) :: z(3)
procedure(work_i), pointer :: p
p => work_alt
call work_alt(z)
end subroutine
end module
