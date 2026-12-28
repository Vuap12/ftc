module client
use api
contains
subroutine work(x)
integer, intent(in) :: x(3)
!$fort observe(x)
end subroutine
subroutine choose()
interface
subroutine ext(y)
integer, intent(in) :: y(3)
end subroutine
end interface
procedure(work_i), pointer :: p
p => work
p => ext
end subroutine
subroutine other()
interface
subroutine ext(z)
integer, intent(in) :: z(3)
end subroutine
end interface
end subroutine
end module
