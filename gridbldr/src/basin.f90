!----------------------------------------------------------------------
subroutine remove_plateaus
	use gb
	implicit none

	integer :: i, j
	real(dr) :: xc, yc, dc
	real(dr) :: sum_x, sum_y
	real(dr) :: min_x, max_x
	real(dr) :: min_y, max_y
	real(dr) :: min_nprop, max_nprop
	real(dr) :: size_normal, nprop_fac
	logical, allocatable :: adjust_elev(:)

	allocate(adjust_elev(nn),stat=ialloc)
	call check_alloc(ialloc,'Adjust elevation array')

	adjust_elev(:)=.false.

	if(.not. rect_mesh) then
		if(recalc_nicon) call node_connections
	else
		if(recalc_nicon_quad) call node_connections_from_quads
	endif

	! if elevations are exactly the same then adjust
	! compute grid extents and centroid 
	sum_x=0.0d0
	min_x=1.0e20
	max_x=-1.0e20
	min_y=1.0e20
	max_y=-1.0e20
	min_nprop=1.0e20
	max_nprop=-1.0e20
	do i=1,nn
		sum_x=sum_x+x(i)
		sum_y=sum_y+y(i)
		min_x=min(min_x,x(i))
		max_x=max(max_x,x(i))
		min_y=min(min_y,y(i))
		max_y=max(max_y,y(i))
		min_nprop=min(min_nprop,nprop(i))
		max_nprop=max(max_nprop,nprop(i))
		do j=1,nicon(i) ! find grid minimums
			if(nprop(icon(i,j)) == nprop(i)) then  ! flag for adjustment
				if(.not. check(node(i),chosen)) adjust_elev(i)=.true.   ! do not adjust outlet nodes
				cycle 
			endif
		end do
	end do 

	size_normal=sqrt((max_x-min_x)*(max_y-min_y))/2.0
	nprop_fac=1.0e-3  ! 1 mm if metres elev
	xc=sum_x/float(nn)
	yc=sum_y/float(nn)
	
	do i=1,nn
		if(adjust_elev(i)) then
			dc=sqrt((xc-x(i))**2 + (yc-y(i))**2)
			nprop(i)=nprop(i)-dc/size_normal*nprop_fac 
		endif
	end do

end subroutine remove_plateaus
!----------------------------------------------------------------------
subroutine find_sub_basins
	use gb
	implicit none

	integer :: i, j

	if(.not. rect_mesh) then
		if(recalc_nicon) call node_connections
	else
		if(recalc_nicon_quad) call node_connections_from_quads
	endif


	if(allocated(basin_num)) deallocate(basin_num)
	allocate(basin_num(nn),stat=ialloc)
	call check_alloc(ialloc,'Basin number array')

	basin_num(:)=0

	nbasin=0

	! trace each node to the exit
	node_loop: do i=1,nn

		do j=1,nicon(i) ! find grid minimums
			if(nprop(icon(i,j)) < nprop(i)) then  ! not a low point
				cycle node_loop
			endif
		end do

		! New basin
		nbasin=nbasin+1
		basin_nd(nbasin)=i
		basin_num(i)=nbasin
		!call draw_node(i,yellow,sn_sz)
        !call plabel3(nbasin,sngl(x(i)),sngl(y(i)),cx*.5,white)

	end do node_loop

end subroutine find_sub_basins
!----------------------------------------------------------------------
subroutine nodes_to_basins
	use gb
	implicit none

	integer :: i,j,k, nd_cur
	logical :: found
	real(dr) :: slope_max, dist, dslope
	integer :: nmax
	

	! trace each node to the basin_nd
	node_loop: do i=1,nn

		if(check(node(i),chosen)) then
			!call plabel3(basin_num(i),sngl(x(i)),sngl(y(i)),cx*.5,black)
			cycle  ! chosen nodes remain in basin 0, exit point of system
		end if

		if(basin_num(i) /= 0) 	cycle ! already assigned to a basin

		! trace node to basin_nd
		found=.false.
		nd_cur=i

		do while (.not. found)
			slope_max=0.0d0
			nmax=0
			do j=1,nicon(nd_cur) ! for current node, find neighbour with steepest slope
				dist=sqrt((x(nd_cur)-x(icon(nd_cur,j)))**2 + (y(nd_cur)-y(icon(nd_cur,j)))**2)
				dslope=nprop(icon(nd_cur,j))-nprop(nd_cur)
				if(dslope < slope_max) then
					slope_max=dslope
					nmax=icon(nd_cur,j)
				endif
			end do

			if(nmax /= 0) then
				nd_cur=nmax
			endif

			if(basin_num(nd_cur) == 0) 	then  ! not assigned yet
				do k=1,nbasin
					if(nd_cur == basin_nd(k)) then
						basin_num(i)=k
						found=.true.
						exit
					endif
				end do
			else
				basin_num(i)=basin_num(nd_cur)
				found=.true.
			endif
		end do

		!if(found) then
		!	call plabel3(basin_num(i),sngl(x(i)),sngl(y(i)),cx*.5,white)
		!else
		!	call draw_node(i,blue,sn_sz)
		!endif

	end do node_loop

end subroutine nodes_to_basins
!----------------------------------------------------------------------
subroutine node_connections_from_quads
	use gb
	implicit none

	integer :: i, j, k, l, i1, i2, i3, i4, ic,  n1, n2

	integer new_order(maxnicon),icon_w(maxnicon)
	integer eicon_w(maxnicon,2)
	real angle(maxnicon)

	if(.not. recalc_nicon_quad) return

	if(allocated(nicon)) deallocate(nicon,icon,eicon)
	allocate(nicon(nn),icon(nn,maxnicon),eicon(nn,maxnicon,2),stat=ialloc)
	call check_alloc(ialloc,'Node connection arrays')

	!     Clear connection data
	do i=1,nn
		nicon(i)=0
		do j=1,maxnicon
			icon(i,j)=0
			eicon(i,j,1)=0
			eicon(i,j,2)=0
		enddo
	enddo

	do l=1,ne,2
		i1=in(l,1)
		i2=in(l,2)
		i3=in(l+1,2)
		i4=in(l+1,3)
		call make_list(l,i1,i2)
		call make_list(l,i1,i3)
		call make_list(l,i1,i4)
		call make_list(l,i2,i1)
		call make_list(l,i2,i3)
		call make_list(l,i2,i4)
		call make_list(l,i3,i1)
		call make_list(l,i3,i2)
		call make_list(l,i3,i4)
		call make_list(l,i4,i1)
		call make_list(l,i4,i2)
		call make_list(l,i4,i3)
	end do

	!     Compute angles and sort
	do i=1,nn
		if(nicon(i).gt.2) then
		i1=icon(i,1)
		!         Change i1 to downstream boundary node if in list
		do j=1,nicon(i)
			ic=icon(i,j)
			if(check(node(ic),out_bndy)) then
			do k=1,onbn
				n1=obn(k)
				n2=obn(k+1)
				if(n1.eq.i .and. n2.eq.ic) then
					i1=ic
					exit
				endif
			end do
			endif
		end do

		do j=1,nicon(i)
			i2=icon(i,j)
			if(i2.eq.i1) then
				angle(j)=0.0
			else
				call int_angle(x(i2),y(i2),x(i),y(i),x(i1),y(i1),angle(j))
			endif
		end do
		call indexx(nicon(i),angle,new_order,maxnicon)

		!         Copy orig sorted to work array
		do j=1,nicon(i)
			icon_w(j)=icon(i,new_order(j))
			eicon_w(j,1)=eicon(i,new_order(j),1)
			eicon_w(j,2)=eicon(i,new_order(j),2)
		end do

		!         Copy work to orig
		do j=1,nicon(i)
			icon(i,j)=icon_w(j)
			eicon(i,j,1)=eicon_w(j,1)
			eicon(i,j,2)=eicon_w(j,2)
		end do

		endif
	end do

	recalc_nicon_quad=.false.

end subroutine node_connections_from_quads
!----------------------------------------------------------------------
subroutine nprop_from_basin_exit_elev
	use gb
	implicit none

	integer :: i

	do i=1,nn
		nprop(i)=max(nprop(i),basin_exit_elev(basin_num(i)))
	end do

	cur_nprp_name='Ponded '//cur_nprp_name

end subroutine nprop_from_basin_exit_elev
!----------------------------------------------------------------------
subroutine search_basin_exit_elev
	use gb
	implicit none

	integer :: i, j, k, i1, i2, ib1, ib2, ipass, drain_node
	real(dr) :: drain_elev
	logical :: merging_basins=.true.

    integer :: lc(0:maxbasin)

	ipass=1

	do while (merging_basins)

		!write(99,*) 'pass ',ipass
		basin_exit_elev(:)=1.e20
		basin_drains_to(:)=0
		basin_drain_node(:)=0

		!call do_screen_plot

		!do i=1,nn
		!	call plabel3(basin_num(i),sngl(x(i)),sngl(y(i)),cx*.5,white)
		!end do

		do i=1,nbasin
			if(check(node(basin_nd(i)),chosen)) then
				!write(99,*) 'basin ',i,' low node ',basin_nd(i),' coincident with outlet'
				basin_exit_elev(i)=nprop(basin_nd(i))
				basin_drain_node(i)=basin_nd(i)
			endif
		end do

		do i=1,nn     ! find connections with two different basin nodes on each end
			do j=1,nicon(i)
				i1=i
				i2=icon(i,j)
				if(i2 > i1) then  ! only consider connections to higher numbered nodes
					ib1=basin_num(i1)
					ib2=basin_num(i2)
					if(ib1 /= ib2) then  ! on a basin divide
						if(nprop(i1) >= nprop(i2)) then
							drain_elev=nprop(i1)
							drain_node=i1
						else
							drain_elev=nprop(i2)
							drain_node=i2
						endif
						if(drain_elev < basin_exit_elev(ib1))  then
							basin_exit_elev(ib1) = drain_elev
							basin_drains_to(ib1)=ib2
							basin_drain_node(ib1)=drain_node
						endif
						if(drain_elev < basin_exit_elev(ib2))  then
							basin_exit_elev(ib2) = drain_elev
							basin_drains_to(ib2)=ib1
							basin_drain_node(ib2)=drain_node
						end if
					endif
				endif
			end do	
		enddo

		!write(99,*) '       basin   drains_to    basin_exit_elev basin_drain_node'
		!do i=1,nbasin
		!	write(99,*) i, basin_drains_to(i), basin_exit_elev(i), basin_drain_node(i)
 			!call draw_node(basin_drain_node(i),blue,sn_sz)
		!end do



		lc(:)=0  ! basin condensation code
		merging_basins = .false.
		do i=1,nbasin   ! do not include basin 0  
			do j=i+1,nbasin  ! check against other basins
				if(basin_drains_to(i) == j .and. basin_drains_to(j) == i) then ! merge basins
					!write(99,*) ' merging basins ',i,j
					merging_basins=.true.
				
				    do k=j,nbasin
						lc(k)=lc(k)+1
					end do
					! renumber basin j
					do k=1,nn
						if(basin_num(k) == j) basin_num(k)=i   ! merge basin i and j 
					end do
					exit
				end if
			end do
		end do

		nbasin=nbasin-lc(nbasin)
		do i=1,nn
			basin_num(i)=basin_num(i)-lc(basin_num(i))
		end do
		do i=1,nbasin
			basin_nd(i)=basin_nd(i+lc(i))
		end do

		ipass=ipass+1

	end do

end subroutine search_basin_exit_elev
