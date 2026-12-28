module m
interface
subroutine outside(a) bind(c)
integer, intent(in) :: a(3)
end subroutine
end interface
contains
subroutine work(x) bind(c)
integer, intent(in) :: x(3)
!$fort observe(x)
end subroutine
subroutine choose()
procedure(outside), pointer :: p
p => work
end subroutine
end module
