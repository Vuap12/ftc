program count
  use m
  integer :: t(6,6,6)
  real(8) :: x(0:7,0:7,0:7), u(0:7,0:7,0:7)
  x = 0
  call sweep(6, 3, x, u, t)
  print *, int(x(3,6,1))
end program
