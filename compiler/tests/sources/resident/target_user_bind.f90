module m
type :: callbacks
contains
procedure, nopass :: apply => work
generic :: bind => apply
end type
type :: actions
contains
procedure, nopass :: bind => invoke
end type
contains
integer function work(x, y)
integer, intent(in) :: x(3), y(3)
!$fort observe(y)
work = 1
end function
subroutine invoke(x,y)
integer, intent(in) :: x(3), y(3)
integer :: k
k = work(x,y)
end subroutine
subroutine run(first, second)
integer, intent(in) :: first(3), second(3)
type(callbacks) :: p
integer :: k
associate (obj => p)
k = obj%bind(first, second)
end associate
end subroutine
subroutine execute(one, two)
integer, intent(in) :: one(3), two(3)
type(actions) :: a
call a%bind(one, two)
end subroutine
end module
