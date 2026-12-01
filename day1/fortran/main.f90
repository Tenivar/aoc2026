
program main

    use array_tools
    implicit none

    integer, allocatable :: x(:)
    integer, allocatable :: ordered(:,:)
    integer :: n

    ! Read the array
    x = read_array('input.txt')

    ! Order unique values by frequency
    ordered = order_array(x)
    n = size(ordered, 1)

    print *, "Most frequent", product(ordered(1:3, 1))
    print *, "Less frequent", product(ordered(n-2:n, 1))

    ! ! Display results
    ! do i = 1, size(ordered,1)
    !     print *, ordered(i,1), ordered(i,2)
    ! end do

end program main
