module api
type :: relay
contains
procedure,nopass :: send => unknown
end type
contains
subroutine unknown(cb,v)
interface
subroutine cb(w)
integer,intent(in),target :: w(3)
end subroutine
end interface
integer,intent(in),target :: v(3)
call cb(v)
end subroutine
end module
