
module array_tools

    use iso_fortran_env, only: iostat_end
    implicit none

contains

    !=============================================
    ! Read an integer array from a text file
    !=============================================

    function read_array(filename) result(x)

        character(len=*), intent(in) :: filename
        integer, allocatable :: x(:)
        integer :: n, unit, ios, dummy

        open(newunit=unit, file=filename, &
             status='old', action='read', iostat=ios)

        if (ios /= 0) error stop 'Cannot open file'

        ! Count the number of elements
        n = 0

        do
            read(unit, *, iostat=ios) dummy

            if (ios == iostat_end) exit
            if (ios /= 0) error stop 'Invalid input'

            n = n + 1
        end do

        ! Allocate and read the array
        allocate(x(n))

        rewind(unit)

        if (n > 0) read(unit, *) x

        close(unit)

    end function read_array


    !=============================================
    ! Return unique values sorted by frequency
    !=============================================

    function order_array(x) result(ordered)

        integer, intent(in) :: x(:)
        integer, allocatable :: ordered(:,:)
        integer, allocatable :: values(:), freq(:)
        integer :: n, nu, i, j, tmp

        n = size(x)

        allocate(values(n), freq(n))

        ! Identify unique values and frequencies
        nu = 0

        do i = 1, n

            if (.not. any(values(1:nu) == x(i))) then

                nu = nu + 1

                values(nu) = x(i)
                freq(nu) = count(x == x(i))

            end if

        end do

        ! Sort by decreasing frequency
        do i = 1, nu-1
            do j = i+1, nu

                if (freq(j) > freq(i)) then

                    tmp = freq(i)
                    freq(i) = freq(j)
                    freq(j) = tmp

                    tmp = values(i)
                    values(i) = values(j)
                    values(j) = tmp

                end if

            end do
        end do

        ! Construct the output array
        allocate(ordered(nu,2))

        ordered(:,1) = values(1:nu)
        ordered(:,2) = freq(1:nu)

    end function order_array

end module array_tools
