module bases
  implicit none
  type :: base
  contains
    procedure, private :: fill => base_fill
    generic :: go => fill
  end type
  type, extends(base) :: near
  contains
    procedure :: fill => near_fill
  end type
contains
  subroutine base_fill(self)
    class(base) :: self
  end subroutine
  subroutine near_fill(self)
    class(near) :: self
  end subroutine
end module
module extensions
  use bases
  implicit none
  type, extends(base) :: ext
  contains
    procedure :: fill => ext_fill
  end type
contains
  subroutine ext_fill(self)
    class(ext) :: self
  end subroutine
end module
