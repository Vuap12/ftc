module work
  use fields, only: grid, late
contains
  subroutine step(a)
    real(8), intent(inout) :: a(:,:)
    a = grid
    a = late
  end subroutine
end module
