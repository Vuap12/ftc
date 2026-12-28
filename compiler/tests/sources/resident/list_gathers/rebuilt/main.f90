program rebuilt
use walls
implicit none
integer :: i
allocate(u(6), w(3))
u = [(1.0d0 * i, i = 1, 6)]
call drive()
!$fort close
end program
