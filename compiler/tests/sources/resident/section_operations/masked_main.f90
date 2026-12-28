program main
  use masked
  implicit none
  integer, parameter :: n = 4
  integer :: a(n, n), b(n, n), i, j

  ! Every value differs, and both signs stand in each row and column.
  do j = 1, n
    do i = 1, n
      b(i, j) = (-1)**(i + j) * (i + 10 * j)
    end do
  end do

  a = 1000
  call where_section(a, b, n)
  print *, a
  a = 1000
  call elsewhere_section(a, b, n)
  print *, a
  a = 1000
  call where_sum(a, b, n)
  print *, a
  a = 1000
  call forall_sum(a, b, n)
  print *, a
  a = 1000
  call forall_section(a, b, n)
  print *, a
  a = 1000
  call forall_where(a, b, n)
  print *, a
  a = 1000
  call where_statement(a, b, n)
  print *, a
  a = 1000
  call forall_statement(a, b, n)
  print *, a
  a = 1000
  call where_whole(a, b, n)
  print *, a
  a = 1000
  call if_construct(a, b, n)
  print *, a
  a = 1000
  call if_statement(a, b, n)
  print *, a
  a = 1000
  call where_outside(a, b, n)
  print *, a
  a = 1000
  call forall_outside(a, b, n)
  print *, a
  a = 1000
  call where_beside_nest(a, b, n)
  print *, a
  a = 1000
  call if_outside(a, b, n)
  print *, a
  a = 1000
  call section_beside_nest(a, b, n)
  print *, a
  a = 1000
  call maximum_beside_nest(a, b, n)
  print *, a
  a = 1000
  call where_in_if(a, b, n)
  print *, a
end program main
