module m
type :: callbacks
contains
procedure, nopass :: bind => work
end type
contains
subroutine work(x, y)
integer, intent(in) :: x(3), y(3)
!$fort observe(y)
end subroutine
subroutine run(first, second)
integer, intent(in) :: first(3), second(3)
type(callbacks) :: p
call p%bind(first, second)
end subroutine
end module
