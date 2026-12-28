module m
type :: actions
contains
procedure,nopass :: run => quiet
generic :: perform => run
end type
contains
subroutine quiet(x)
integer,intent(in),target :: x(3)
end subroutine
subroutine choose(first,second,third)
integer,intent(in) :: first(3),second(3),third(3)
type(actions) :: obj
call obj%run(first)
call obj%perform(second)
call quiet(third)
end subroutine
end module
