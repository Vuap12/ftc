module frames
  implicit none
  integer :: n = 10
  type, abstract :: frame
    integer :: number = 0
  contains
    procedure :: save => frame_save
    procedure(fill_interface), deferred :: fill
    generic :: refill => fill
  end type
  abstract interface
    subroutine fill_interface(self, a)
      import :: frame
      class(frame), intent(inout) :: self
      real(8), contiguous, intent(in) :: a(:)
    end subroutine
  end interface
  type, extends(frame) :: plane
    real(8) :: kept = 0
  contains
    procedure :: fill => plane_fill
  end type
  type, extends(plane) :: shelf
  contains
    procedure :: fill => shelf_fill
  end type
  type :: record
  contains
    procedure :: save => record_save
    procedure :: fill => record_fill
    generic :: refill => fill
  end type
  type(plane) :: planes(2)
  type(shelf) :: top
contains
  subroutine step(a, due)
    real(8), contiguous, intent(inout) :: a(:)
    logical, intent(in) :: due
    integer :: i
    do i = 1, n
      a(i) = a(i) + 1
    end do
    call save_all(a, due)
  end subroutine
  subroutine save_all(a, due)
    real(8), contiguous, intent(in) :: a(:)
    logical, intent(in) :: due
    integer :: i
    do i = 1, size(planes)
      call planes(i)%save(a, due)
    end do
    call top%save(a, due)
    call fill_plane(planes(1), a)
    call refill_frame(top, a)
  end subroutine
  subroutine frame_save(self, a, due)
    class(frame), intent(inout) :: self
    real(8), contiguous, intent(in) :: a(:)
    logical, intent(in) :: due
    if (due) then
      self%number = self%number + 1
      call self%fill(a)
    end if
  end subroutine
  subroutine fill_plane(p, a)
    type(plane), intent(inout) :: p
    real(8), contiguous, intent(in) :: a(:)
    call p%fill(a)
  end subroutine
  subroutine refill_frame(self, a)
    class(frame), intent(inout) :: self
    real(8), contiguous, intent(in) :: a(:)
    call self%refill(a)
  end subroutine
  subroutine plane_fill(self, a)
    class(plane), intent(inout) :: self
    real(8), contiguous, intent(in) :: a(:)
    self%kept = self%kept + a(1)
  end subroutine
  subroutine shelf_fill(self, a)
    class(shelf), intent(inout) :: self
    real(8), contiguous, intent(in) :: a(:)
    self%kept = self%kept + 10 * a(2)
  end subroutine
  subroutine record_save(self, a, due)
    class(record), intent(inout) :: self
    real(8), contiguous, intent(inout) :: a(:)
    logical, intent(in) :: due
    if (due) a(1) = 0
  end subroutine
  subroutine record_fill(self, a)
    class(record), intent(inout) :: self
    real(8), contiguous, intent(inout) :: a(:)
    a(1) = 0
  end subroutine
end module
