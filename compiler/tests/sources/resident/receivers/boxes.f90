module boxes
  implicit none
  type, abstract :: frame
  contains
    procedure(fill_interface), deferred :: fill
  end type
  abstract interface
    subroutine fill_interface(self)
      import :: frame
      class(frame), intent(inout) :: self
    end subroutine
  end interface
  type, extends(frame) :: plane
  contains
    procedure :: fill => plane_fill
  end type
  type :: record
  contains
    procedure :: fill => record_fill
  end type
  type :: holder
    type(plane) :: one
    class(frame), allocatable :: any
  end type
contains
  subroutine plane_fill(self)
    class(plane), intent(inout) :: self
  end subroutine
  subroutine record_fill(self)
    class(record), intent(inout) :: self
  end subroutine
end module
