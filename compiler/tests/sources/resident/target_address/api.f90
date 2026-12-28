module api
use iso_c_binding
type :: record
integer(c_int),pointer :: value
end type
contains
subroutine apply(cb)
interface
subroutine cb(a)
import record
type(record),intent(in) :: a(:)
end subroutine
end interface
end subroutine
end module
