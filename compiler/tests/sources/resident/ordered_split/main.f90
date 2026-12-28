program main
  use sweeps
  implicit none
  integer, parameter :: long = 100000
  real(8) :: x(3), y(3), s
  real(8), allocatable :: many(:)
  integer :: i

  x = [-4d0, 1d0, 2d0]
  s = 0
  !$fort enter
  call read_first(x, s)
  !$fort leave
  print *, "read first", s, x

  ! A start above every value stays, and one below them does not.
  s = 100
  !$fort enter
  call read_first(x, s)
  !$fort leave
  print *, "high start", s, x
  s = 0.5d0
  !$fort enter
  call read_first(x, s)
  !$fort leave
  print *, "low start", s, x

  s = 0
  !$fort enter
  call write_first(x, s)
  !$fort leave
  print *, "write first", s, x

  s = 7
  !$fort enter
  call read_first(x(:0), s)
  !$fort leave
  print *, "empty", s

  x = [-4d0, 0.5d0, 2d0]
  s = 0
  !$fort enter
  call mask_with_if(x, s)
  !$fort leave
  print *, "if", s, x

  x = [-4d0, 0.5d0, 2d0]
  s = 0
  !$fort enter
  call mask_with_merge(x, s)
  !$fort leave
  print *, "merge", s, x

  x = [-9d0, 1d0, 2d0]
  y = [3d0, -5d0, 4d0]
  !$fort enter
  call sweep_twice(x, y, s)
  !$fort leave
  print *, "twice", s, x, y

  ! Enough iterations to accumulate in two steps on the device.
  many = [(sin(real(i, 8)) * i, i = 1, long)]
  s = 0
  !$fort enter
  call read_first(many, s)
  !$fort leave
  print *, "many", s, sum(many)
  s = 0
  !$fort enter
  call mask_with_if(many, s)
  !$fort leave
  print *, "many masked", s, sum(many)
  !$fort close
end program
