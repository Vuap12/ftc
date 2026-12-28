module m
interface
module subroutine forward(y,key)
integer,parameter :: k=4
integer(k) :: key
integer,intent(in) :: y(3)
end subroutine
end interface
interface apply
module subroutine work(x,flag)
integer,parameter :: k=4
integer(k) :: flag
integer,intent(in) :: x(3)
end subroutine
module procedure idle
end interface
contains
subroutine idle(x,flag)
integer(8) :: flag
integer,intent(in) :: x(3)
end subroutine
end module
