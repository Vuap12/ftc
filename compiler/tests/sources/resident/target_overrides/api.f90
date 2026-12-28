module api
type, abstract :: parent
contains
procedure(work_i), deferred, nopass :: run
end type
abstract interface
subroutine work_i(a)
integer, intent(in) :: a(3)
end subroutine
end interface
end module
