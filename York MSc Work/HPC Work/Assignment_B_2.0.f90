program potential_SOR 
	implicit none
	include "mpif.h"
	integer, parameter :: dp=selected_real_kind(15,300)

	!MPI stuff
	integer :: ierr, my_size, my_rank, reqL, reqR, right, left, sreqL, sreqR
	integer, dimension(1:MPI_STATUS_SIZE) :: rLstatus,rRstatus,sLstatus,sRstatus

	!Other variables
	integer :: slice, xmin, xmax
	integer :: x,y,i,j,k,s,max_greys,out_unit
	integer, parameter :: grid_density = 25
	integer, parameter :: r_outer = 10
	integer, parameter :: r_inner = 1
	integer, parameter :: l_outer = 20
	integer, parameter :: l_inner = 5
	integer, parameter :: max_iter = 100000*grid_density
	integer, parameter :: x_grid_size = r_outer*grid_density
	integer, parameter :: y_grid_size = l_outer*grid_density
	integer, parameter :: Nx=x_grid_size
	integer, parameter :: Ny=y_grid_size
	integer, allocatable, dimension(:,:) :: pixels
	logical :: happy, allHappy
	real(kind=dp), parameter :: delta = 1.0e-6_dp
	real(kind=dp), parameter :: potential = 1000.0_dp
	real(kind=dp), allocatable, dimension(:,:) :: old_pot,new_pot,all_pots
	real(kind=dp) :: start_time,stop_time,diff,Tmax,Tmin 
	
	!set up the pgmfile to visualise grid 
	allocate(pixels(0:Nx+1,0:Ny+1),stat=ierr)
	if (ierr/=0) stop 'Error in allocating pixels'
	allocate(all_pots(0:Ny+1,0:Nx+1),stat=ierr)
	if (ierr/=0) stop 'Error in allocating pixels'

	call MPI_init(ierr)
	if (ierr/=0) stop 'Error with MPI_init'
	call MPI_comm_rank(MPI_comm_world,my_rank,ierr)
	if (ierr/=0) stop 'Error with MPI_comm_rank'
	call MPI_comm_size(MPI_comm_world,my_size,ierr)
	if (ierr/=0) stop 'Error with MPI_comm_size'
	right = my_rank+1
	left = my_rank-1

	!set up distributed data approach
	slice = x_grid_size/my_size
	xmin = 1+slice*my_rank
	xmax = xmin+slice
	!cross-check: we presume my_size is a factor of x_grid_size
	!else we have an odd-sized slice and that is not coded up!
	if (mod(x_grid_size,my_size)/=0) then
	print 1,my_size,x_grid_size
	1 	format(' ERROR - number of procs=',i4,' not a factor of x_grid_size=',i8)
	stop
	end if
	!allocate arrays
	allocate(old_pot(0:y_grid_size+1, 0:slice+1),stat=ierr) !allow for halo
	if (ierr/=0) stop 'Out of RAM for old_pot'
	allocate(new_pot(0:y_grid_size+1, 0:slice+1),stat=ierr) !allow for halo
	if (ierr/=0) stop 'Out of RAM for new_pot'

	!initial configuration
	do x=1,r_outer*grid_density !reference plane values
	if (xmax>x .and. xmin<=x) old_pot(1,x-xmin)=potential*((log(real(r_outer))-&
	log(real(x/grid_density)))/(log(real(r_outer))-log(real(r_inner))))
	enddo
	
	do x=1,r_inner*grid_density !inner cable @ potential
	do y=1,l_inner*grid_density
	if (xmax>x .and. xmin<=x) old_pot(y,x-xmin)= potential
	enddo
	enddo
	
	!store start time
	start_time=MPI_wtime()

	!do the main calculation
	big_loop: do s=1,max_iter

	if (my_rank<my_size-1) then
	!send rightmost strip to right-node to be received as left halo
	call MPI_issend(old_pot(1,slice), y_grid_size, MPI_DOUBLE_PRECISION, &
	& right, 1, MPI_comm_world, sreqR, ierr)
	if (ierr/=0) stop 'Error with MPI_issend sreqR'
	!recv right halo from right-node
	call MPI_irecv( old_pot(1,slice+1), y_grid_size, MPI_DOUBLE_PRECISION, &
	& right, 2, MPI_comm_world, reqR, ierr)
	if (ierr/=0) stop 'Error with MPI_irecv reqR'
	endif

	if (my_rank>0) then
	!recv left halo from node to left
	call MPI_irecv(old_pot(1,0), y_grid_size, MPI_DOUBLE_PRECISION, &
	& left, 1, MPI_comm_world, reqL, ierr)
	if (ierr/=0) stop 'Error with MPI_irecv reqL'
	!send leftmost strip to left-node to be received as right halo
	call MPI_issend( old_pot(1,1), y_grid_size, MPI_DOUBLE_PRECISION, &
	& left, 2, MPI_comm_world, sreqL, ierr)
	if (ierr/=0) stop 'Error with MPI_issend sreqL'
	endif
	
	!Update interior points using halo from previous iteration
	do x=2,slice-1
	do y=1,y_grid_size
	new_pot(y,x)=0.25_dp*(old_pot(y+1,x)+old_pot(y-1,x)+old_pot(y,x+1)+old_pot(y,x-1)) &
	+ (0.125/(x+(slice*my_rank)))*(old_pot(y,x+1)-old_pot(y,x-1))
	enddo
	enddo

	!Check that it is safe to update the halo-dependent data
	if (my_rank<my_size-1) then
	call MPI_wait(sreqR,sRstatus,ierr)
	if (ierr/=0) stop 'Error with MPI_wait sreqR'
	call MPI_wait(reqR,rRstatus,ierr)
	if (ierr/=0) stop 'Error with MPI_wait reqR'
	endif
	if (my_rank>0) then
	call MPI_wait(reqL,rLstatus,ierr)
	if (ierr/=0) stop 'Error with MPI_wait reqL'
	call MPI_wait(sreqL,sLstatus,ierr)
	if (ierr/=0) stop 'Error with MPI_wait sreqL'
	endif

	!update halo-dependent points
	do y=1,y_grid_size
	if (xmax>1 .and. xmin<=1) then !update r=0 points separately
	new_pot(y,1)=(2/3)*(old_pot(y,2)) + (1/6)*(old_pot(y+1,1)+old_pot(y-1,1))
	else
	new_pot(y,1)=0.25_dp*(old_pot(y+1,1)+old_pot(y-1,1)+old_pot(y,1+1)+old_pot(y,1-1)) &
	+ (0.125/(1+(slice*my_rank)))*(old_pot(y,1+1)-old_pot(y,1-1))
	endif
	new_pot(y,slice)=0.25_dp*(old_pot(y+1,slice)+old_pot(y-1,slice)+old_pot(y,slice+1)+old_pot(y,slice-1)) &
	+ (0.125/(slice+(slice*my_rank)))*(old_pot(y,slice+1)-old_pot(y,slice-1))
	enddo

	!reinforce sources of potential
	do x=1,r_outer*grid_density !reference plane points
	if (xmax>x .and. xmin<=x) new_pot(1,x-xmin)=potential*((log(real(r_outer))-&
	log(real(x/grid_density)))/(log(real(r_outer))-log(real(r_inner))))
	enddo
	
	do x=1,r_inner*grid_density !inner cable points
	do y=1,l_inner*grid_density
	if (xmax>x .and. xmin<=x) new_pot(y,x-xmin)= potential
	enddo
	enddo
	
	!ensure symmetry is applied across z-axis
	do y=1,y_grid_size
	if (xmax>2 .and. xmin<=2) new_pot(y,0)=old_pot(y,2)
	enddo

	!check for convergence
	if (mod(j,y_grid_size)==0) then
	diff = sum(abs(new_pot(1:y_grid_size,1:slice)- old_pot(1:y_grid_size,1:slice)))
	happy=(diff<delta)
	call MPI_allreduce(happy,allHappy,1,MPI_LOGICAL,MPI_LAND,MPI_comm_world,ierr)
	if (ierr/=0) stop 'Error with MPI_allreduce'
	if (allHappy) exit big_loop
	end if

	!update old <- new
	old_pot=new_pot
	enddo big_loop

	!store stop time
	stop_time=MPI_wtime()

	!check if exited due to convergence or out of iterations
	if (allHappy) then
	print *, my_rank, 'HAPPY'
	!print results
	x=1
	if (xmax>x .and. xmin<=x) print *,'(0,7.5) value =',new_pot(int(7.5*grid_density),1)
	x=int(6*grid_density)
	if (xmax>x .and. xmin<=x) print *,'(6,5) value =',new_pot(int(5*grid_density),x-xmin)
	x=int(5*grid_density)
	if (xmax>x .and. xmin<=x) print *,'(5,12.5) value =',new_pot(int(12.5*grid_density),x-xmin)
	else
	print *, my_rank, 'UNHAPPY - NEED MORE ITERATIONS'
	end if
	print *, my_rank, 'Calc took ',stop_time-start_time,' seconds'
	
	!gather all values into single array
	call MPI_Gather(new_pot(1,1),slice*(Ny+2),MPI_DOUBLE_PRECISION,all_pots,&
	slice*(Ny+2),MPI_DOUBLE_PRECISION,0,MPI_comm_world,ierr)
	
	!variables for producing image
	max_greys=255
	Tmax=maxval(all_pots)
	Tmin=minval(all_pots)
	
	!calculate values for greyscale image
	if (my_rank==0) then
	do y=1,Ny
	do x=1,Nx
		pixels(x,y)=int((all_pots(y,x)-Tmin)*max_greys/(Tmax-Tmin))
	enddo
	enddo
	
	!write greyscale values to pgm file
	out_unit=10
	open(file='hpot.pgm',unit=out_unit,status='unknown')
	write (out_unit,11) 'P2'                 !pgm magic number
	write (out_unit,12) Nx,Ny                !width, height
	write (out_unit,13) max_greys            !max gray value
	do y=Ny,1,-1
	do x=1,Nx-15,15
		write (out_unit,14) (pixels(x+k-1,y),k=1,15)  !each line < 70 chars
	enddo
	write (out_unit,14) (pixels(k,y),k=x,Nx)
	enddo
	
	close (unit=out_unit)

	11 format(a2)
	12 format(i10,1x,i10)
	13 format(i10)
	14 format (15(1x,i3))
	endif

	!clean up at the end
	deallocate(old_pot,stat=ierr)
	if (ierr/=0) stop 'Error in deallocating old_pot'
	deallocate(new_pot,stat=ierr)
	if (ierr/=0) stop 'Error in deallocating new_pot'
	deallocate(pixels,stat=ierr)
	if (ierr/=0) stop 'Error in deallocating pixels'
	deallocate(all_pots,stat=ierr)
	if (ierr/=0) stop 'Error in deallocating all_pots'
	
	call MPI_finalize(ierr)
	if (ierr/=0) stop 'Error with MPI_finalize'
end program potential_SOR