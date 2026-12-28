module api
implicit none
abstract interface
subroutine work_i(a)
integer, intent(in) :: a(3)
end subroutine
end interface
contains
subroutine apply(cb)
procedure(work_i) :: cb
end subroutine
end module
