module m
type :: active
contains
procedure, nopass :: run => work
end type
type :: passive
contains
procedure, nopass :: run => quiet
end type
contains
subroutine work(x)
integer, intent(in) :: x(3)
!$fort observe(x)
end subroutine
subroutine quiet(y)
integer, intent(in) :: y(3)
end subroutine
subroutine choose(first, second)
integer, intent(in) :: first(3), second(3)
type(active) :: p
type(passive) :: q
call p%run(first)
call q%run(second)
end subroutine
end module
