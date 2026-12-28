program main
  use columns, only: step
  implicit none
  integer :: a(3,3), b(3,3), i

  a = reshape([(i, i=1,9)], shape(a))
  b = a - 5
  call step(a, b, 3)
  print *, a
end program
