!----------------------------------------------------------------------
subroutine process_gen_file
	use gb
	implicit none

	integer :: i, j, n_area

	integer,allocatable :: jnt(:)   ! new node numbers i.e. jnt(10) = new node number for old node 10

	allocate(jnt(nn_in),stat=ialloc)
	call check_alloc(ialloc,'process_gen_file work array')  
	jnt(:)=0  ! if not assigned yet

	area=0
	nn=0

	! Copy to dll outer boundary node list
	onbn=onbn_in
	call reallocate_outer_boundary_arrays(onbn)
	do i=1,onbn_in
		call new_node(nn,x_in(obn_in(i)),y_in(obn_in(i)))  ! all outer boundary nodes are kept
		call set(node(nn),out_bndy)
		call set(node(nn),any_bndy)
		jnt(obn_in(i))=nn 
		obn(i)=nn
	end do
	obn(0)=jnt(obn_in(0))


	! Form area boundaries from bn_in arrays
    call gb_message('Processing polygons...')
	do n_area=1,area_in
		if(bn_in(n_area,0) /= 0) then   ! treat as a polygon
			area=area+1
			plot_area(area)=.true.
			nbn(area)=nbn_in(n_area)
			hole(area)=hole_in(n_area)
			call reallocate_boundary_arrays(area,nbn(area))
			do j=0,nbn_in(n_area)
				
				if(jnt(bn_in(area,j)) == 0) then   ! this node hasn't been assigned yet
					call new_node(nn,x_in(bn_in(area,j)),y_in(bn_in(area,j)))  ! keep this boundary node
					call set(node(nn),out_bndy)
					call set(node(nn),any_bndy)
					jnt(bn_in(area,j))=nn 
					bn(area,j)=nn
				else
					bn(area,j)=jnt(bn_in(area,j))   ! re-assign new node number 
				endif
			end do
			if(area==1) call plot_defaults
		    call gb_progress(int(real(n_area)/real(area)*100))
		endif
		elength(area)=elength_in(area)
		if(.not. plan_view) then
			y_elength(area)=y_elength_in(area)
		end if
		stretch_factor(area)=stretch_factor_in(area)
		ndrop_rate(area)=ndrop_rate_in(area)
	end do
	call plot_area_boundaries

	call gb_message_close


	! treat the rest as cuts
    call gb_message('Processing addlines...')
	do n_area=1,area_in
		if(bn_in(n_area,0) == 0) then   ! treat as a cut (i.e. addline in feflow)
			call reallocate_cut_arrays(nbn_in(n_area))
			do j=1,nbn_in(n_area)
				xcut(j)=x_in(bn_in(n_area,j))
				ycut(j)=y_in(bn_in(n_area,j))
			end do
			ncut=nbn_in(n_area)
			call add_cut
		endif
	    call gb_progress(int(real(n_area)/real(area)*100))
	end do	

	deallocate(jnt)

	call gb_message_close

    call reallocate_element_arrays(nn)  ! so nprop is allocated and can be used in gen_edit, node info option 

end subroutine process_gen_file
!----------------------------------------------------------------------
subroutine disconnect_bnodes(k,nc1,nc2)
	use gb
	implicit none

	integer :: i, k, nc1, nc2, nbn_old, ndum

	integer :: ldum(0:nb_cur)

	!       If nc1 is greater than nc2 swap  
	if(nc1.gt.nc2) then
		ndum=nc2
		nc2=nc1
		nc1=ndum
	endif
	if(abs(nc2-nc1) < 2) then
		call warn_wait('Must choose at least 3 nodes') 
		return 
	endif

	!
	!     Make a copy of area k boundary list and save the position of the
	!     start (nc1) and end (nc2) nodes in the list.
	area=area+1
	call reallocate_boundary_arrays(area,1)
	if(allocated(elength_in)) then
		if(area > area_in) then
			elength(area)=elength_in(1)
		else
			elength(area)=elength_in(area)
		endif
	endif
	if(elength(area) == 0.0) then ! case where .dig file is being read
		elength(area)=elength(1) 
	endif
	hole(area)=.true.  ! cutoff wall section is a hole
	plot_area(area)=.true.
	do i=0,nbn(k)
		ldum(i)=bn(k,i)
	end do
	nbn_old=nbn(k)

	!
	! Generate new nodes and renumber the area boundary list from nc1+1 to nc2-1
	do i=1,nbn_old
		if(i > nc1 .and. i < nc2) then
			call new_node(nn,x(bn(k,i)),y(bn(k,i)))
			bn(k,i)=nn
		endif
	end do

	!  Build the new area boundary list from nc1 to nc2
	nbn(area)=0
	do i=nc1,nc2
		nbn(area)=nbn(area)+1
		bn(area,nbn(area))=ldum(i)
	end do
	!  ...then backwards from nc2 to nc1
	ndum=nn
	do i=1,nc2-nc1-1
		nbn(area)=nbn(area)+1
		bn(area,nbn(area))=ndum
		ndum=ndum-1
	end do

	bn(area,0)=ndum+1
	!
	continue
	
end subroutine disconnect_bnodes
!----------------------------------------------------------------------
subroutine set_ob_dir
	use gb
	implicit none

	integer :: i
	real(dr), allocatable :: dum_x(:),dum_y(:)

	real(dr) :: ang, tot_ang1, tot_ang2

	allocate(dum_x(nn), dum_y(nn), stat=ialloc)
	call check_alloc(ialloc,'set_ob_dir work arrays')
	
	call int_angle(x(nn),y(nn),x(1),y(1),x(2),y(2),ang)
	tot_ang1=ang
	do i=2,nn-1
		call int_angle(x(i-1),y(i-1),x(i),y(i),x(i+1),y(i+1),ang)
		tot_ang1=tot_ang1+ang
	end do
	call int_angle(x(nn-1),y(nn-1),x(nn),y(nn),x(1),y(1),ang)
	
	call int_angle(x(1),y(1),x(nn),y(nn),x(nn-1),y(nn-1),ang)
	tot_ang2=ang
	do i=nn-1,2,-1
		call int_angle(x(i+1),y(i+1),x(i),y(i),x(i-1),y(i-1),ang)
		tot_ang2=tot_ang2+ang
	end do
	call int_angle(x(2),y(2),x(1),y(1),x(nn),y(nn),ang)
	
	if(tot_ang1.lt.tot_ang2) return
	
	do i=1,nn
		dum_x(i)=x(i)
		dum_y(i)=y(i)
	end do
	
	do i=1,nn
		x(i)=dum_x(nn-i+1)
		y(i)=dum_y(nn-i+1)
	end do

	deallocate(dum_x, dum_y)

	
end subroutine set_ob_dir
!----------------------------------------------------------------------
subroutine add_cut
	use gb
	implicit none

	integer :: jj,ncut_new
	logical :: split

	do    
		call calc_segments
		call analyze_cut(split)
		if(n_int.gt.0) then
			call tie_in_cut
		endif
		if(split) then
			xcut(1)=xi(n_int)
			ycut(1)=yi(n_int)
			ncut_new=1
			do jj=nct(n_int)+1,ncut
				ncut_new=ncut_new+1
				call reallocate_cut_arrays(ncut_new)
				xcut(ncut_new)=xcut(jj)
				ycut(ncut_new)=ycut(jj)
			end do
			ncut=ncut_new
		else
			exit
		endif
	end do

end subroutine add_cut
!----------------------------------------------------------------------
subroutine update_area(i_int,tie_in_start,nds,tie_in_end,nde)
	use gb
	implicit none

	integer :: i, k, i_int, nds, nde, nc1, nc2, nbn_old, ndum, old_nn, nn_s, nn_e, inc

	real(dr) :: rs1, rs2

	integer :: ldum(0:nb_cur)
	logical :: tie_in_start,tie_in_end

	!     This version only updates the nodes which make up the segments which
	!     are cut and adds the new segments formed by the cut.  The area
	!     boundary lists are formed once later.
	!
	k=ae(i_int-1)
	!
	!     If the intercept points are tied in to existing nodes, the variables
	!     nds and nde will contain the appropriate node numbers, and nothing
	!     needs to be done here.  If new nodes are being generated at each
	!     intercept, compute the new node number, assign the node coordinates
	!     and update the area boundary list.  The new numbers will be stored in
	!     nds and nde.
	if(.not. tie_in_start) then
		call update_area_boundary(k,usne(i_int-1),nds)
	endif
	!
	if(.not. tie_in_end) then
		!     If the cut leaves and enters the boundary in the same segment then
		!     the usn dsn relationship of the second new node will be altered by the
		!     insertion of the first.  This is corrected here.
		if(nsg(i_int-1).eq.nsg(i_int)) then   ! same segment
			!       If first intercept is leaving an area with a
			!       lower number than it is entering, then the rs was calculated for
			!       the area leaving.  It should be corrected to apply to the area
			!       entering so that it is inserted properly in update area.
			if(al(i_int-1).gt.0 .and. al(i_int-1).lt.ae(i_int-1)) then
				rs1=1.-rs(i_int-1)
				rs2=1.-rs(i_int)
			else
				rs1=rs(i_int-1)
				rs2=rs(i_int)
			endif
			if(rs1.lt.rs2) then   ! nds upstream of nde
				call update_area_boundary(k,nds,nde)
			else                        ! nde upstream of nds
				call update_area_boundary(k,usnl(i_int),nde)
				usne(i_int)=nds
			endif
		else
			call update_area_boundary(k,usnl(i_int),nde)
		endif
	endif
	!
	!     Make a copy of area k boundary list and save the position of the
	!     start (nc1) and end (nc2) nodes in the list.
	area=area+1
	call reallocate_boundary_arrays(area,1)
	if(allocated(elength_in)) then
		if(area > area_in) then
			elength(area)=elength_in(1)
		else
			elength(area)=elength_in(area)
		endif
	endif
	if(elength(area) == 0.0) then ! case where .dig file is being read
		elength(area)=elength(1) 
	endif
	hole(area)=.false.
	plot_area(area)=.true.
	do i=0,nbn(k)
		ldum(i)=bn(k,i)
		if(bn(k,i).eq.nds) nc1=i
		if(bn(k,i).eq.nde) nc2=i
	end do
	nbn_old=nbn(k)
	!
	!     If the cut number nct is the same for the start and end intercepts then
	!     there are no intervening cut nodes and we simply split the old boundary
	!     list in two around the cut without generating any new nodes.
	!     Also, if the cut number of the start is 1 less than the cut number of
	!     the end and the rcut of the start is 1.0 (then they are essentially in
	!     the same cut) and we don't have to insert nodes.
	!
	if(nct(i_int-1).eq.nct(i_int) .or. (nct(i_int-1).eq.nct(i_int)-1 .and. abs(rc(i_int-1)-1.0).lt.1.e-37) ) then  ! no new nodes needed
		!       If nc1 is greater than nc2 then the cut enters the area downstream
		!       of the point of exit.  In this case swap the start and end node
		!       numbers.
		if(nc1.gt.nc2) then
			ndum=nc2
			nc2=nc1
			nc1=ndum
		endif
		!
		!       Copy the boundary portion from 1 to nds
		nbn(k)=0
		do i=1,nc1
			call reallocate_boundary_arrays(area,nbn(k))
			nbn(k)=nbn(k)+1
			bn(k,nbn(k))=ldum(i)
		end do
		!       Copy the boundary portion from nde to the end
		do i=nc2,nbn_old
			call reallocate_boundary_arrays(area,nbn(k))
			nbn(k)=nbn(k)+1
			bn(k,nbn(k))=ldum(i)
		end do
		bn(k,0)=ldum(nbn_old)
		!
		!       Create the new area by copying the nodes from nds to nde
		nbn(area)=0
		do i=nc1,nc2
			nbn(area)=nbn(area)+1
			bn(area,nbn(area))=ldum(i)
			!
			!     If the final intercept n_int is entering the original area k, we may
			!     have to modify update the information if it now enters the new area
			!     instead.
			if(ae(n_int).eq.k) then
				if(usnl(n_int).eq.bn(area,nbn(area))) ae(n_int)=area
			endif
		end do
		bn(area,0)=ldum(nc2)
		!
	else  ! new nodes needed
		old_nn=nn
		!       Define the coordinates of the new nodes
		do i=nct(i_int-1)+1,nct(i_int)
			call new_node(nn,xcut(i),ycut(i))
		end do
		!       Store the start and end numbers of the new nodes
		nn_s=old_nn+1
		nn_e=nn
		!
		!       If nc1 is greater than nc2 then the cut enters the area downstream
		!       of the point of exit.  In this case swap the start and end node
		!       numbers and the counter direction inc.
		inc=1
		if(nc1.gt.nc2) then
			ndum=nc2
			nc2=nc1
			nc1=ndum
			nn_s=nn
			nn_e=old_nn+1
			inc=-1
		endif
		!
		!       Copy the boundary portion from 1 to nc1
		nbn(k)=0
		do i=1,nc1
			nbn(k)=nbn(k)+1
			bn(k,nbn(k))=ldum(i)
		end do
		!       Insert the new nodes
		do i=nn_s,nn_e,inc
			call reallocate_boundary_arrays(area,nbn(k))
			nbn(k)=nbn(k)+1
			bn(k,nbn(k))=i
		end do
		
		!       Copy the boundary portion from nde to the end
		do  i=nc2,nbn_old
			call reallocate_boundary_arrays(area,nbn(k))
			nbn(k)=nbn(k)+1
			bn(k,nbn(k))=ldum(i)
		end do
		bn(k,0)=ldum(nbn_old)
		
		! Copy the part of the new are from nc1 to nc2
		nbn(area)=0
		do i=nc1,nc2
			call reallocate_boundary_arrays(area,nbn(area))
			nbn(area)=nbn(area)+1
			bn(area,nbn(area))=ldum(i)
			
			! If the final intercept n_int is entering the original area k, we may
			! have to modify update the information if it now enters the new area
			! instead.
			if(ae(n_int).eq.k) then
				if(usnl(n_int).eq.bn(area,nbn(area))) ae(n_int)=area
			endif
			
		end do
		! Insert the new nodes
		do i=nn_e,nn_s,-inc
			call reallocate_boundary_arrays(area,nbn(area))
			nbn(area)=nbn(area)+1
			bn(area,nbn(area))=i
		end do
		bn(area,0)=nn_s
	endif
	
end subroutine update_area
!----------------------------------------------------------------------
subroutine update_outer_area(i_int,tie_in_start,nds,tie_in_end,nde)
	use gb
	implicit none

	integer :: k, i_int, nds, nde

	real(dr) :: rs1, rs2

	logical :: tie_in_start,tie_in_end

	!     This version only updates the nodes which make up the segments which
	!     are cut and adds the new segments formed by the cut.  The area
	!     boundary lists are formed once later.
	!
	k=ae(i_int-1)
	!
	!     If the intercept points are tied in to existing nodes, the variables
	!     nds and nde will contain the appropriate node numbers, and nothing
	!     needs to be done here.  If new nodes are being generated at each
	!     intercept, compute the new node number, assign the node coordinates
	!     and update the area boundary list.  The new numbers will be stored in
	!     nds and nde.
	if(.not. tie_in_start) then
		call update_outer_boundary(usne(i_int-1),nds)
	endif
	!
	if(.not. tie_in_end) then
		!     If the cut leaves and enters the boundary in the same segment then
		!     the usn dsn relationship of the second new node will be altered by the
		!     insertion of the first.  This is corrected here.
		if(nsg(i_int-1).eq.nsg(i_int)) then   ! same segment
			!       If first intercept is leaving an area with a
			!       lower number than it is entering, then the rs was calculated for
			!       the area leaving.  It should be corrected to apply to the area
			!       entering so that it is inserted properly in update area.
			if(al(i_int-1).gt.0 .and. al(i_int-1).lt.ae(i_int-1)) then
				rs1=1.-rs(i_int-1)
				rs2=1.-rs(i_int)
			else
				rs1=rs(i_int-1)
				rs2=rs(i_int)
			endif
			if(rs1.lt.rs2) then   ! nds upstream of nde
				call update_outer_boundary(nds,nde)
			else                        ! nde upstream of nds
				call update_outer_boundary(usnl(i_int),nde)
				usne(i_int)=nds
			endif
		else
			call update_outer_boundary(usnl(i_int),nde)
		endif
	endif
	
end subroutine update_outer_area
!----------------------------------------------------------------------
subroutine calc_al_ae(i_int,skip)
	use gb
	implicit none

	integer :: i, i_int, n0, n1, n2, n3, nc_ds
	real(dr) :: phi, phi2  
	logical :: entering,skip
	real(dr) :: xds,yds
	integer :: a1,a2
	!
	skip=.false.
	if(i_int.gt.1) then
		do i=1,i_int-1
			if(abs(xi(i)-xi(i_int)).lt.1.e-37 .and. abs(yi(i)-yi(i_int)).lt.1.e-37) then
				skip=.true.
				return
			endif
		end do
	endif
	!
	!     Given the intercept number and info, this routine determines which
	!     area the segment containing the intercept is entering (ae) and which
	!     it is leaving (al)
	!
	!     These are the area and node numbers of the boundary segment we are
	!     testing
	a1=seg_area(nsg(i_int),1)
	a2=seg_area(nsg(i_int),2)
	n1=seg_node(nsg(i_int),1)
	n2=seg_node(nsg(i_int),2)
	!
	!     This is the cut node number downstream of the intercept (inside area)
	nc_ds=nct(i_int)+1
	!
	!     Simplest case is where  0.0 < rs and rs < 1.0
	if(rs(i_int).gt.0.0 .and. rs(i_int).lt.1.0) then
		call direct(xcut(nc_ds),ycut(nc_ds), x(n1),y(n1),x(n2),y(n2),entering)
		if(entering) then
			ae(i_int)=a1
			usne(i_int)=n1
			al(i_int)=a2
			usnl(i_int)=n2
		else
			ae(i_int)=a2
			usne(i_int)=n2
			al(i_int)=a1
			usnl(i_int)=n1
		endif
	
	else
		!
		!       Special case where the intercept hits an existing boundary node.
		!       Depending on where the cut hits the segment, we will get either the
		!       downstream node number n3 or the upstream node number n0.  We will
		!       then check the angles to see which area is being entered.  Have to
		!       watch out for a node which lies on 3 or more segments and be sure to
		!       get the proper node n0 or n3.
		!
		!       We also have to check if the cut segment r is 1.0.  In this case
		!       nc_ds and either n1 or n2 are the same.  We should calculate an x
		!       and y coordinate xds,yds of a point at an r=1.1 or so, which will be
		!       downstream on the cut.  Use this point for calcs.
		if(abs(rc(i_int)-1.0).lt.1.e-37) then
			xds=xcut(nct(i_int))*(-0.1)+xcut(nc_ds)*1.1
			yds=ycut(nct(i_int))*(-0.1)+ycut(nc_ds)*1.1
		else
			xds=xcut(nc_ds)
			yds=ycut(nc_ds)
		endif
		!
		if(abs(rs(i_int)-1.0).lt.1.e-37) then  ! get downstream node number n3
			call find_dsn(a1,n1,n2,n3)
			call int_angle(x(n1),y(n1),x(n2),y(n2),x(n3),y(n3),phi)
			call int_angle(x(n1),y(n1),x(n2),y(n2),xds,yds,phi2)
			if(phi2.lt.phi) then
				entering=.true.
			else
				entering=.false.
			endif
			if(entering) then
				ae(i_int)=a1
				usne(i_int)=n1
				al(i_int)=a2
				usnl(i_int)=n3
			else
				call find_dsn(a2,n1,n2,n3)
				call int_angle(x(n3),y(n3),x(n2),y(n2),x(n1),y(n1),phi)
				call int_angle(x(n3),y(n3),x(n2),y(n2),xds,yds,phi2)
				if(phi2.lt.phi) then
					entering=.true.
				else
					entering=.false.
				endif
				if(entering) then
					ae(i_int)=a2
					usne(i_int)=n3
					al(i_int)=a1
					usnl(i_int)=n2
				else
					skip=.true.
					return
				endif
			endif
		else                  ! get upstream node number n0
			call find_dsn(a1,n2,n1,n0)
			call int_angle(x(n0),y(n0),x(n1),y(n1),x(n2),y(n2),phi)
			call int_angle(x(n0),y(n0),x(n1),y(n1),xds,yds,phi2)
			if(phi2.lt.phi) then
				entering=.true.
			else
				entering=.false.
			endif
			if(entering) then
				ae(i_int)=a1
				usne(i_int)=n0
				al(i_int)=a2
				usnl(i_int)=n2
			else
				call find_dsn(a2,n2,n1,n0)
				call int_angle(x(n2),y(n2),x(n1),y(n1),x(n0),y(n0),phi)
				call int_angle(x(n2),y(n2),x(n1),y(n1),xds,yds,phi2)
				if(phi2.lt.phi) then
					entering=.true.
				else
					entering=.false.
				endif
				if(entering) then
					ae(i_int)=a2
					usne(i_int)=n2
					al(i_int)=a1
					usnl(i_int)=n0
				else
					skip=.true.
					return
				endif
			endif
		endif
	endif

end subroutine calc_al_ae
!----------------------------------------------------------------------
subroutine analyze_cut(split)
	use gb
	implicit none

	integer :: i, j, k, ia, id, ig, ih, ii, ij
	real(dr) :: xc1, yc1, xc2, yc2
	real(dr) :: xs1, ys1, xs2, ys2
	real(dr) :: x_tmp, y_tmp
	real(dr) :: del, del2
	real(dr) :: rseg, rcut
	real(dr) :: b,c, e, f 

	logical :: extended,split,skip, a_repeat


	extended=.false.
	split=.false.
	! This subroutine computes all potential intercepts between the cut and the
	! area boundaries and puts them in order from start to end of cut
	! Restart here if cut must be extended
	do

		! Loop over the cut segment by segment
		n_int=0
		xi(:)=0.0
		yi(:)=0.0
		do i=1,ncut-1
			xc1=xcut(i)
			yc1=ycut(i)
			xc2=xcut(i+1)
			yc2=ycut(i+1)
			! Loop over the existing segments
			do j=1,nseg
				xs1=x(seg_node(j,1))
				ys1=y(seg_node(j,1))
				xs2=x(seg_node(j,2))
				ys2=y(seg_node(j,2))
				!
				!  The following 6 lines determine if the two segments intersect
				del=(xs1-xs2)*(yc2-yc1)-(ys1-ys2)*(xc2-xc1)
				del2=(xc1-xc2)*(ys2-ys1)-(yc1-yc2)*(xs2-xs1)
				if (abs(del).gt.0.0 .and. abs(del2).gt.0.0) then
					rseg=1.-((yc2-yc1)*(xc2-xs2)-(xc2-xc1)*(yc2-ys2))/del
					rcut=1.-((ys2-ys1)*(xs2-xc2)-(xs2-xs1)*(ys2-yc2))/del2
					if (rseg.ge.0.0  .AND. rseg.le.1.0 .AND. rcut.ge.0.0 .AND. rcut.le.1.0)    then
						
						! Skip this intercept if rcut=0.0 and it's not the first cut
						! segment.
						if(rcut.lt.1e-10 .and. i.gt.1) exit
						!
						! They intersect, update the information for intercept n_int
						! where:
						!   xi  = x coordinate
						!   yi  = y coordinate
						!   nsg = boundary segment number
						!   rs  = fraction of boundary segment from start to intercept
						!   nct = cutting segment number
						!   rc  = fraction of cut segment from start to intercept
						!   al  = area # segment is leaving (calculated in calc_al_ae)
						!   ae  = area # segment is entering 
						a_repeat=.false.            
						if(n_int > 0) then ! check for duplicate intercept 
							x_tmp=xs1*(1.0-rseg)+xs2*rseg
							y_tmp=ys1*(1.0-rseg)+ys2*rseg
							do k=1,n_int
								if(abs(x_tmp-xi(k)) < 1e-5 .and. abs(y_tmp-yi(k)< 1.e-5)) then
									a_repeat=.true.
								endif
							end do
						endif
						if(.not. a_repeat) then
							n_int=n_int+1
							xi(n_int)=xs1*(1.0-rseg)+xs2*rseg
							yi(n_int)=ys1*(1.0-rseg)+ys2*rseg
							nsg(n_int)=j
							rs(n_int)=rseg
							nct(n_int)=i
							rc(n_int)=rcut
							call calc_al_ae(n_int,skip)
							if(skip) n_int=n_int-1   ! abandon intercept
						endif
					endif
				endif
			end do
		end do

		if(n_int.eq.0) then
			if(.not. extended) then
				call extend_cut_upstream
				call extend_cut_downstream
				extended=.true.
				cycle
			else
				return
			endif
		else
			if(nct(1).ne.1 .and. al(1).ne.0) then
				call extend_cut_upstream
				cycle
			endif
			if(nct(n_int).ne.ncut-1 .and. ae(n_int).ne.0) then
				call extend_cut_downstream
				cycle
			endif
		endif

		exit
	end do

	! sort the intercepts from start of cut to end of cut
	outer: do j=2,n_int
		ia=nct(j)
		b=xi(j)
		c=yi(j)
		id=nsg(j)
		e=rc(j)
		f=rs(j)
		ig=ae(j)
		ih=usne(j)
		ii=al(j)
		ij=usnl(j)
		do i=j-1,1,-1
			
			if(nct(i).lt.ia .or. nct(i).eq.ia .and. rc(i).lt.e) then
				nct(i+1)=ia
				xi(i+1)=b
				yi(i+1)=c
				nsg(i+1)=id
				rc(i+1)=e
				rs(i+1)=f
				ae(i+1)=ig
				usne(i+1)=ih
				al(i+1)=ii
				usnl(i+1)=ij
				cycle outer			
			endif
			
			nct(i+1)=nct(i)
			rs(i+1)=rs(i)
			xi(i+1)=xi(i)
			yi(i+1)=yi(i)
			nsg(i+1)=nsg(i)
			rc(i+1)=rc(i)
			ae(i+1)=ae(i)
			usne(i+1)=usne(i)
			al(i+1)=al(i)
			usnl(i+1)=usnl(i)
		end do
		i=0
		nct(i+1)=ia
		xi(i+1)=b
		yi(i+1)=c
		nsg(i+1)=id
		rc(i+1)=e
		rs(i+1)=f
		ae(i+1)=ig
		usne(i+1)=ih
		al(i+1)=ii
		usnl(i+1)=ij
	end do outer
	

	!call plot_gendat
	call plot_cut
	! call key_pause !debug
	
	outer2: do i=1,n_int
		if(i.gt.1 .and. i.lt.n_int) then
			do j=1,i-1
				if(ae(i).eq.ae(j)) then
					!              call range_error('An area may only be crossed once',
					!     &         'with a single cut. ','Truncating invalid portion.')
					n_int=i
					split=.true.
					exit outer2
				endif
			end do
		endif
	end do outer2
	
end subroutine analyze_cut
!----------------------------------------------------------------------
subroutine extend_cut_downstream
	use gb
	implicit none

	integer :: j
	real(dr) :: rext
	real(dr) :: xc1, yc1, xc2, yc2
	real(dr) :: xs1, ys1, xs2, ys2
	real(dr) :: del, del2
	real(dr) :: rseg, rtmp
	
	!       There are nodes downstream of the last intercept which are inside
	!       the outer boundary but which will be lost unless the cut is extended
	!       Make room for a new cut node
	! Loop over the existing segments to find nearest intercept to 2nd cut node
	rext=1.e20
	xc1=xcut(ncut-1)
	yc1=ycut(ncut-1)
	xc2=xcut(ncut)
	yc2=ycut(ncut)
	do j=1,nseg
		xs1=x(seg_node(j,1))
		ys1=y(seg_node(j,1))
		xs2=x(seg_node(j,2))
		ys2=y(seg_node(j,2))
		!  The following 6 lines determine if the two segments intersect
		del=(xs1-xs2)*(yc2-yc1)-(ys1-ys2)*(xc2-xc1)
		del2=(xc1-xc2)*(ys2-ys1)-(yc1-yc2)*(xs2-xs1)
		if (abs(del).gt.0.0 .and. abs(del2).gt.0.0) then
			rseg=1.-((yc2-yc1)*(xc2-xs2)-(xc2-xc1)*(yc2-ys2))/del
			rtmp=1.-((ys2-ys1)*(xs2-xc2)-(xs2-xs1)*(ys2-yc2))/del2
			if (rseg.ge.0.0  .AND. rseg.le.1.0 .AND. rtmp.lt.rext .AND. rtmp.gt.0.0)    then
				rext=rtmp+.01
			endif
		endif
	end do
	!       Establish the new node way out there
	ncut=ncut+1
	call reallocate_cut_arrays(ncut)
	xcut(ncut)=xc1*(1.0-rext)+xc2*rext
	ycut(ncut)=yc1*(1.0-rext)+yc2*rext

end subroutine extend_cut_downstream
!----------------------------------------------------------------------
subroutine extend_cut_upstream
	use gb
	implicit none

	integer :: j
	real(dr) :: rext
	real(dr) :: xc1, yc1, xc2, yc2
	real(dr) :: xs1, ys1, xs2, ys2
	real(dr) :: del, del2
	real(dr) :: rseg, rtmp
	
	!       There are nodes upstream of the first intercept which are inside
	!       the outer boundary but which will be lost unless the cut is extended
	!       Make room for a new cut node
	! Loop over the existing segments to find nearest intercept to 2nd cut node
	rext=-1.e20
	xc1=xcut(1)
	yc1=ycut(1)
	xc2=xcut(2)
	yc2=ycut(2)
	do j=1,nseg
		xs1=x(seg_node(j,1))
		ys1=y(seg_node(j,1))
		xs2=x(seg_node(j,2))
		ys2=y(seg_node(j,2))
		!  The following 6 lines determine if the two segments intersect
		del=(xs1-xs2)*(yc2-yc1)-(ys1-ys2)*(xc2-xc1)
		del2=(xc1-xc2)*(ys2-ys1)-(yc1-yc2)*(xs2-xs1)
		if (abs(del).gt.0.0 .and. abs(del2).gt.0.0) then
			rseg=1.-((yc2-yc1)*(xc2-xs2)-(xc2-xc1)*(yc2-ys2))/del
			rtmp=1.-((ys2-ys1)*(xs2-xc2)-(xs2-xs1)*(ys2-yc2))/del2
			if (rseg.ge.0.0  .AND. rseg.le.1.0 .AND. rtmp.gt.rext .AND. rtmp.lt.1.0)    then
				rext=rtmp-.01
			endif
		endif
	end do

	do j=ncut,1,-1
		xcut(j+1)=xcut(j)
		ycut(j+1)=ycut(j)
	end do

	xcut(1)=xc1*(1.0-rext)+xc2*rext
	ycut(1)=yc1*(1.0-rext)+yc2*rext
	ncut=ncut+1
	call reallocate_cut_arrays(ncut)

end subroutine extend_cut_upstream
!----------------------------------------------------------------------
subroutine tie_in_cut
	use gb
	implicit none

	integer :: i, nds, nde

	logical :: tie_in_start,tie_in_end
	
	!  This routine determines whether or not to create a new node at the
	!  intercept or tie in to an existing node.
	!
	call check_tie_in(xi(1),yi(1),tie_in_start,nds)
	if(.not. tie_in_start) then
		if(al(1).eq.0) then
			call update_outer_boundary(usne(1),nds)
		else
			call update_area_boundary(al(1),usnl(1),nds)
		endif
	endif

	if(n_int.ge.2) then
		do i=2,n_int
			call check_tie_in(xi(i),yi(i),tie_in_end,nde)
			if(ae(i-1).eq.0) then   ! outer boundary
				call update_outer_area(i,tie_in_start,nds,tie_in_end,nde)
			else
				call update_area(i,tie_in_start,nds,tie_in_end,nde)
			endif
			tie_in_start=tie_in_end
			nds=nde
		end do
	else
		nde=nds
	endif

	if(.not. tie_in_end) then
		if(ae(n_int).eq.0) then
			call update_outer_boundary(usnl(n_int),nde)
		else
			call update_area_boundary(ae(n_int),usne(n_int),nde)
		endif
	endif

end subroutine tie_in_cut
!----------------------------------------------------------------------
subroutine check_tie_in(xtie,ytie,tie_in,p_node)
	use gb
	implicit none

	logical tie_in
	integer p_node
	real(dr) xtie,ytie,difx,dify
	
	! Find closest node and calculate distances
	call gen_find_node(xtie,ytie,p_node)
	difx=abs(xtie-x(p_node))
	dify=abs(ytie-y(p_node))
	
	if (difx.lt.1.e-5 .and. dify.lt.1.e-5) then ! node exists
		tie_in=.true.
	else
		tie_in=.false.
		call new_node(nn,xtie,ytie)
		p_node=nn
	endif
	
end subroutine check_tie_in
!
!----------------------------------------------------------------------
subroutine find_dsn(karea,nopp,nhere,nfind)
	use gb
	implicit none

	integer :: j, n1, n2, nhere, nopp, karea, nfind

	!     This subroutine finds the node number nfind of the segment which is
	!     connected to the segment defined by nodes nopp and nhere, nopp being
	!     the node on the opposite end.  We have to make sure one of the area
	!     numbers of the found segment matches area to rule out segments that
	!     join this node but do not bound the area of interest, which could
	!     happen if three or more segments meet at a node.
	logical :: found
	
	found=.false.
	do j=1,nseg
		n1=seg_node(j,1)
		n2=seg_node(j,2)
		if (n1.eq.nhere) then
			if(n2.ne.nopp) then
				if(seg_area(j,1).eq.karea .or. seg_area(j,2).eq.karea) then
					nfind=n2
					exit
				endif
			endif
		endif
		if (n2.eq.nhere) then
			if(n1.ne.nopp) then
				if(seg_area(j,1).eq.karea .or. seg_area(j,2).eq.karea) then
					nfind=n1
					exit
				endif
			endif
		endif
	end do
	
end subroutine find_dsn
!----------------------------------------------------------------------
subroutine calc_segments
	use gb
	implicit none

	integer :: i, j, k, n1, n2 

	logical prev_def

	!     Form a list of unique boundary segment pairs.  These pairs have the
	!     following properties:
	!        (1) seg_node(i,1) is upstream node for seg_area(i,1)
	!            seg_node(i,2) is upstream node for seg_area(i,2)
	!        (2) if seg_area(i,2) is 0 then this is an outer boundary segment

	nseg=0
	seg_node(:,:)=0
	seg_area(:,:)=0

	call gb_message('Calculating segment information...')
	do k=1,area
		do i=0,nbn(k)-1   ! loop over area segments
			n1=bn(k,i)
			n2=bn(k,i+1)
			if(n1==0 .or. n2==0) then
				call mess_laf 
				call IWinOpen(nwx,nwy,60,8) 
				call IWinOutCentre(2,  & 
				'Error during grid generation') 
				call IWinOutCentre(4,  & 
				'A node with incidence zero arose.') 
				call IWinOutCentre(7,'Press any key to continue') 
				call key_pause 
				call IWinClose(2) 
				stop
			endif
			prev_def=.false.
			do j=1,nseg
				if (n1.eq.seg_node(j,2) .and. n2.eq.seg_node(j,1)) then
					prev_def=.true.
					seg_area(j,2)=k
					exit
				endif
			end do
			if (.not. prev_def) then
				call new_segment(nseg,n1,n2,k,0,0,0)
			endif
		end do
		call gb_progress(int(real(k)/real(area)*100))
	end do

	call gb_message_close

end subroutine calc_segments
!----------------------------------------------------------------------
subroutine gen_find_node(x1,y1,p_node)
	use gb
	implicit none

	integer :: i, p_node
	real(dr) :: x1,y1, dist_min, f1

	dist_min=1.0e20
	do i=1,nn
		f1=sqrt((x1-x(i))**2+((y1-y(i))*scr_ratio)**2)
		if(f1.lt.dist_min) then
			p_node=i
			dist_min=f1
		endif
	end do

end subroutine gen_find_node



