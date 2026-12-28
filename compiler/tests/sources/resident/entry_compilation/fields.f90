module grid
integer :: nx
real(8) :: dx
end module
module fields
use grid
contains
subroutine step(a,b)
real(8),intent(inout)::a(-1:),b(-1:)
integer::i
do i=1,nx
a(i)=a(i)+dx
enddo
end subroutine
subroutine carried(b)
real(8),intent(inout)::b(-1:)
integer::i
do i=2,nx
b(i)=b(i-1)+1
enddo
end subroutine
end module
