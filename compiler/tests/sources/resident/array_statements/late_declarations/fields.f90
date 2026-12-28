module fields
  integer, parameter :: m = 4
  real(8) :: grid(m, m)
  type frame
    integer :: count = 0
  contains
    procedure :: next
  end type
  real(8) :: late(m, m)
contains
  subroutine next(self)
    class(frame), intent(inout) :: self
    self%count = self%count + 1
  end subroutine
end module
