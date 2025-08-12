program Q7_MPI
	use mpi !allows use of mpi library
	implicit none
	
	!initialises all necessary parameters
	integer, parameter :: dp = selected_real_kind(15,300)
	integer,allocatable,dimension(:) :: status
	integer :: my_rank,n,ierr
	real(kind=dp) :: current_temps(100,100), new_temps(100,100) !two 100x100 arrays
	real(kind=dp) :: ijval, jival, avval, time_taken, t0, t1
	integer :: i, j, k, l, m, equal
	real(kind=dp) :: array(100,27), temp_array(100,27), temp_array1(100,25), temp_array2(100,25), temp_array3(100,25)
	
	!allocate status array
	allocate(status(1:MPI_STATUS_SIZE),stat=ierr)
	if (ierr/=0) stop 'Error allocating status array'

	!initialise MPI world
	call MPI_init(ierr)
	if (ierr/=MPI_success) stop 'Error in MPI_init'

	!get size (total number of processors) within MPI world
	call MPI_comm_size(MPI_comm_world,n,ierr)
	if (ierr/=MPI_success) stop 'Error in MPI_comm_size'

	!get my rank on each different processor within MPI world (0 to num_procs-1)
	call MPI_comm_rank(MPI_comm_world,my_rank,ierr)
	if (ierr/=MPI_success) stop 'Error in MPI_comm_rank'
	
	!creates initial grid with zeroes everywhere apart from the heat sources
	do i = 1,100
		do j = 1,100
			current_temps(i,j) = 0
		end do
	end do
	current_temps(50,50) = 10
	current_temps(40,40) = 7
	current_temps(70,75) = -2
	
	!start timer
	t0 = MPI_Wtime()
	
	!while the new array is different to the current array
	equal = 0
	do while (equal <= 7000)
		new_temps = current_temps
		
		do i = 2,99
			do j = 2,25 !only computes for the first 100/n values
			!calculates nearest neighbour average for every point in the grid section
				ijval = current_temps(i,j)+current_temps(i+1,j)+current_temps(i-1,j)
				jival = current_temps(i,j+1)+current_temps(i,j-1)
				avval = 0.2*(ijval+jival)
				new_temps(i,j) = avval !store in new_temps
			end do
		end do
		
		do i = 1,3
			if (my_rank == 0) then !send the necessary section of the whole grid to each processor
				call MPI_send(current_temps(1,25*i), 2700, MPI_DOUBLE_PRECISION, i, i, MPI_comm_world, ierr)
				if (ierr/=MPI_success) stop 'Error in MPI_send'
			end if
		end do
		
		if (my_rank == 1) then !each processor receives their required values
			call MPI_recv(temp_array(1,1), 2700, MPI_DOUBLE_PRECISION, 0, 1, MPI_comm_world, status, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_recv'
		else if (my_rank == 2) then !each processor receives their required values
			call MPI_recv(temp_array(1,1), 2700, MPI_DOUBLE_PRECISION, 0, 2, MPI_comm_world, status, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_recv'
		else if (my_rank == 3) then !each processor receives their required values
			call MPI_recv(temp_array(1,1), 2700, MPI_DOUBLE_PRECISION, 0, 3, MPI_comm_world, status, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_recv'
		end if
		
		do i = 2,99
			do j = 2,26
			!calculates nearest neighbour average for every point in the grid section
			!for every processor
				ijval = temp_array(i,j)+temp_array(i+1,j)+temp_array(i-1,j)
				jival = temp_array(i,j+1)+temp_array(i,j-1)
				avval = 0.2*(ijval+jival)
				array(i,j) = avval !store in array
			end do
		end do
		
		
		if (my_rank == 1) then !ensures data is returned in order
		!send the storage array back to rank 0
			call MPI_send(array(1,2), 2500, &
			MPI_DOUBLE_PRECISION, 0, 1, MPI_comm_world, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_send'
		else if (my_rank == 2) then
			call MPI_send(temp_array(1,2), 2500, &
			MPI_DOUBLE_PRECISION, 0, 2, MPI_comm_world, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_send'
		else if (my_rank == 3) then
			call MPI_send(temp_array(1,2), 2500, &
			MPI_DOUBLE_PRECISION, 0, 3, MPI_comm_world, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_send'
		else
			call MPI_recv(temp_array1(1,1), 2500, &
			MPI_DOUBLE_PRECISION, 1, 1, MPI_comm_world, status, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_recv'
			call MPI_recv(temp_array2(1,1), 2500, &
			MPI_DOUBLE_PRECISION, 2, 2, MPI_comm_world, status, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_recv'
			call MPI_recv(temp_array3(1,1), 2500, &
			MPI_DOUBLE_PRECISION, 3, 3, MPI_comm_world, status, ierr)
			if (ierr/=MPI_success) stop 'Error in MPI_recv'
		end if
		
		new_temps(1:100,26:50) = temp_array1
		new_temps(1:100,51:75) = temp_array2
		new_temps(1:100,76:100) = temp_array3
		
		do m = 1, 100 !enforce T=0 boundary on all sides
			new_temps(1,m) = 0
			new_temps(m,1) = 0
			new_temps(100,m) = 0
			new_temps(m,100) = 0
		end do
		!maintain heat sources
		new_temps(50,50) = 10
		new_temps(40,40) = 7.2
		new_temps(70,75) = -1.2
		!equality check
		equal = equal + 1
		!set current temps equal to new temps
		current_temps = new_temps
	end do
	
	!end timer
	t1 = MPI_Wtime()
	time_taken = t1-t0
	
	!output value at required coordinate
	print*, 'Value at (5.5,5.5) =', new_temps(55,55)
	print*, 'Time taken with', n, 'processors =', time_taken

	! finalise MPI
	call MPI_finalize(ierr)
	if (ierr/=MPI_success) stop 'Error in MPI_finalize'

	! deallocate the status array
	deallocate(status,stat=ierr)
	if (ierr/=0) stop 'Error deallocating status array'

!end program 
end program Q7_MPI