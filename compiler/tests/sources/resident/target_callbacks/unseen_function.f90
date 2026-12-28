module m
interface
integer function ext(a)
integer, intent(in) :: a(3)
end function
end interface
contains
integer function work(x)
integer, intent(in) :: x(3)
!$fort observe(x)
work = sum(x)
end function
subroutine choose()
procedure(ext), pointer :: p
p => work
end subroutine
end module
