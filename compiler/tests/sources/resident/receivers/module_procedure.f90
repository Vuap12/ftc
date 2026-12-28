module parent
  use boxes, only: plane
  implicit none
  interface
    module subroutine run(p, q)
      type(plane), intent(inout) :: p, q
    end subroutine
    module function make() result(made)
      type(plane) :: made
    end function
  end interface
end module
submodule (parent) child
contains
  module procedure run
    use boxes, only: plane => record
    call p%fill()
  end procedure
  module procedure make
    use boxes, only: plane => record
    call made%fill()
  end procedure
end submodule
