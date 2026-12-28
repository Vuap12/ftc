module work
  integer :: a(6)
contains
  subroutine touch()
    integer :: i
    do i = 1, size(a)
      a(i) = a(i) + 1
    end do
  end subroutine
  subroutine step()
    block
      type box
      contains
        procedure, nopass :: foo => touch
      end type
      type(box) :: obj
      call obj%foo()
    end block
  end subroutine
end module
