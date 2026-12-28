module client
use api, only: base => parent
type, extends(base) :: child
contains
procedure, nopass :: run => work
end type
type, extends(child) :: leaf
contains
procedure, nopass :: run => other
end type
type :: unrelated
contains
procedure, nopass :: run => quiet
end type
contains
subroutine work(a)
integer, intent(in) :: a(3)
!$fort observe(a)
end subroutine
subroutine other(a)
integer, intent(in) :: a(3)
end subroutine
subroutine quiet(a)
integer, intent(in) :: a(3)
end subroutine
end module
