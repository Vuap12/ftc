program main
  use work
  implicit none
  real(8) :: a(6,3), b(0:5,0:2)
  integer :: list(1), k, j
  do k = 2, 5
    n = k
    a = reshape([(real(j, 8), j = 1, 18)], [6, 3])
    call step(a, b, 2d0, list)
    print '(18f6.1)', a
  end do
end program
