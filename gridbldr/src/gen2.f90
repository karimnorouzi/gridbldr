!----------------------------------------------------------------------
subroutine initialize_segment_arrays(proposed)
	use gb
	implicit none

	integer :: proposed

	if(proposed > ns_cur) ns_cur=proposed

	if(allocated(seg_node)) then
		deallocate(seg_node, seg_el, seg_area, seg_is)
	endif

	allocate(seg_node(ns_cur,2),seg_el(ns_cur,2), seg_area(ns_cur,2), seg_is(ns_cur),stat=ialloc)
	call check_alloc(ialloc,'initial segment arrays')
    seg_node(:,:)=0
    seg_area(:,:)=0
	seg_el(:,:)=0
	seg_is(:)=0

end subroutine initialize_segment_arrays
!----------------------------------------------------------------------
subroutine reallocate_segment_arrays(ns_rqst)
    use gb
	implicit none

	real, parameter :: ns_mult=1.5
	integer :: ns_new

	integer :: ns_rqst, i

	integer, allocatable :: seg_node_tmp(:,:) 
	integer, allocatable :: seg_el_tmp(:,:) 
	integer, allocatable :: seg_area_tmp(:,:) 
	integer, allocatable :: seg_is_tmp(:) 

	if(ns_rqst >= ns_cur) then  ! reallocate seg_node etc

		ns_new=nint(ns_rqst*ns_mult)

		allocate(seg_node_tmp(ns_new,2),seg_el_tmp(ns_new,2), seg_area_tmp(ns_new,2), seg_is_tmp(ns_new), stat=ialloc)
		call check_alloc(ialloc,'allocate temp segment arrays')
		seg_node_tmp(:,:)=0
		seg_el_tmp(:,:)=0
		seg_area_tmp(:,:)=0
		seg_is_tmp(:)=0

		! copy current data
		do i=1,ns_cur
			seg_node_tmp(i,:)	=	seg_node(i,:)
			seg_el_tmp(i,:)		=	seg_el(i,:)
			seg_area_tmp(i,:)	=	seg_area(i,:)
			seg_is_tmp(i)		=	seg_is(i)
		end do

		! destroy arrays
		deallocate(seg_node, seg_area, seg_el, seg_is)
		! reallocate
		allocate(seg_node(ns_new,2),seg_el(ns_new,2), seg_area(ns_new,2), seg_is(ns_new), stat=ialloc)
		call check_alloc(ialloc,'reallocate segment arrays')

		! copy current data
		do i=1,ns_cur
			seg_node(i,:)	=	seg_node_tmp(i,:)	
			seg_el(i,:)		=	seg_el_tmp(i,:)		
			seg_area(i,:)	=	seg_area_tmp(i,:)	
			seg_is(i)		=	seg_is_tmp(i)	
		end do

		ns_cur=ns_new
		!debug write(99,*) ' ns_cur ',ns_cur

	end if

end subroutine reallocate_segment_arrays
!----------------------------------------------------------------------
subroutine new_segment(nnseg,n1,n2,a1,a2,l1,l2)
    use gb
	implicit none

	integer :: nnseg, n1, n2, a1, a2, l1, l2

	nnseg=nnseg+1

	call reallocate_segment_arrays(nnseg)

	seg_node(nnseg,1)=n1
	seg_node(nnseg,2)=n2
	seg_area(nnseg,1)=a1
	seg_area(nnseg,2)=a2
	seg_el(nnseg,1)=l1
	seg_el(nnseg,2)=l2

end subroutine new_segment
!----------------------------------------------------------------------
subroutine initialize_cut_arrays(proposed)
	use gb
	implicit none
	integer :: proposed

	if(proposed > nc_cur) nc_cur=proposed

	if(allocated(nsg)) then
		deallocate(nsg,nct,al,ae,usne,usnl,xcut,ycut,xi,yi,rc,rs)
	endif

	allocate(nsg(nc_cur),nct(nc_cur),al(nc_cur),ae(nc_cur),usne(nc_cur), &
		usnl(nc_cur),xcut(nc_cur),ycut(nc_cur),xi(nc_cur),yi(nc_cur),rc(nc_cur), &
		rs(nc_cur), stat=ialloc)
	call check_alloc(ialloc,'initial cut arrays')
	nsg(:)=0
	nct(:)=0
	al(:)=0
	ae(:)=0
	usne(:)=0
	usnl(:)=0
	xcut(:)=0
	ycut(:)=0
	xi(:)=0.0d0
	yi(:)=0.0d0
	rc(:)=0.0d0
	rs(:)=0.0d0

end subroutine initialize_cut_arrays
!----------------------------------------------------------------------
subroutine reallocate_cut_arrays(nc_rqst)
    use gb
	implicit none

	real, parameter :: nc_mult=1.5

	integer :: i
	integer :: nc_rqst, nc_new

	integer, allocatable :: nsg_tmp(:)
	integer, allocatable :: nct_tmp(:)
	integer, allocatable :: al_tmp(:)
	integer, allocatable ::	ae_tmp(:)
	integer, allocatable ::	usne_tmp(:)
	integer, allocatable ::	usnl_tmp(:)
	real(dr), allocatable ::	xcut_tmp(:)
	real(dr), allocatable ::	ycut_tmp(:)
	real(dr), allocatable ::	xi_tmp(:)
	real(dr), allocatable ::	yi_tmp(:)
	real, allocatable ::	rc_tmp(:)
	real, allocatable ::	rs_tmp(:)

	if(nc_rqst >= nc_cur) then  ! reallocate nsg etc

		nc_new=nint(nc_rqst*nc_mult)

		allocate(nsg_tmp(nc_cur), &
			nct_tmp(nc_cur), &
			al_tmp(nc_cur), &
			ae_tmp(nc_cur), &
			usne_tmp(nc_cur), &
			usnl_tmp(nc_cur), &
			xcut_tmp(nc_cur), &
			ycut_tmp(nc_cur), &
			xi_tmp(nc_cur), &
			yi_tmp(nc_cur), &
			rc_tmp(nc_cur), &
			rs_tmp(nc_cur), stat=ialloc)
		call check_alloc(ialloc,'allocate temp cut boundary arrays')
		nsg_tmp(:)=0
		nct_tmp(:)=0
		al_tmp(:)=0
		ae_tmp(:)=0
		usne_tmp(:)=0
		usnl_tmp(:)=0
		xcut_tmp(:)=0
		ycut_tmp(:)=0
		xi_tmp(:)=0.0d0
		yi_tmp(:)=0.0d0
		rc_tmp(:)=0.0d0
		rs_tmp(:)=0.0d0

		! copy current data
		do i=1,nc_cur
			nsg_tmp(i)	=nsg(i)
			nct_tmp(i)	=nct(i)
			al_tmp(i)	=al(i)
			ae_tmp(i)	=ae(i)
			usne_tmp(i)	=usne(i)
			usnl_tmp(i)	=usnl(i)
			xcut_tmp(i)	=xcut(i)
			ycut_tmp(i)	=ycut(i)
			xi_tmp(i)	=xi(i)
			yi_tmp(i)	=yi(i)
			rc_tmp(i)	=rc(i)
			rs_tmp(i)	=rs(i)
		end do

		! destroy arrays
		deallocate(nsg,nct,al,ae,usne,usnl,xcut,ycut,xi,yi,rc,rs)
		! reallocate
		allocate(nsg(nc_new), &
			nct(nc_new), &
			al(nc_new), &
			ae(nc_new), &
			usne(nc_new), &
			usnl(nc_new), &
			xcut(nc_new), &
			ycut(nc_new), &
			xi(nc_new), &
			yi(nc_new), &
			rc(nc_new), &
			rs(nc_new), stat=ialloc)
		call check_alloc(ialloc,'reallocate cut arrays')
		nsg(:)=0
		nct(:)=0
		al(:)=0
		ae(:)=0
		usne(:)=0
		usnl(:)=0
		xcut(:)=0
		ycut(:)=0
		xi(:)=0.0d0
		yi(:)=0.0d0
		rc(:)=0.0d0
		rs(:)=0.0d0

		! copy current data
		do i=1,nc_cur
			nsg(i)	=	nsg_tmp(i)	
			nct(i)	=	nct_tmp(i)	
			al(i)	=	al_tmp(i)	
			ae(i)	=	ae_tmp(i)	
			usne(i)	=	usne_tmp(i)	
			usnl(i)	=	usnl_tmp(i)	
			xcut(i)	=	xcut_tmp(i)	
			ycut(i)	=	ycut_tmp(i)	
			xi(i)	=	xi_tmp(i)	
			yi(i)	=	yi_tmp(i)	
			rc(i)	=	rc_tmp(i)	
			rs(i)	=	rs_tmp(i)	
		end do

		nc_cur=nc_new
		!debug write(99,*) ' nc_cur ',nc_cur

	end if

end subroutine reallocate_cut_arrays
!----------------------------------------------------------------------
subroutine reallocate_lbn(nl_rqst)
    use gb
	implicit none

	real, parameter :: nl_mult=1.5

	integer :: i
	integer :: nl_rqst, nl_new

	integer, allocatable :: lbn_tmp(:)	! boundary node list


	if(nl_rqst >= nl_cur) then  ! reallocate in etc

		nl_new=nint(nl_rqst*nl_mult)

		allocate(lbn_tmp(0:nl_new), stat=ialloc)
		call check_alloc(ialloc,'allocate temp lbn array')
		lbn_tmp(:)=0

		! copy current data
		do i=0,nl_cur
			lbn_tmp(i)	=	lbn(i)
		end do

		! destroy arrays
		deallocate(lbn)
		! reallocate
		allocate(lbn(0:nl_new), stat=ialloc)
		call check_alloc(ialloc,'reallocate lbn array')

		! copy current data
		do i=0,nl_cur
			lbn(i)		=	lbn_tmp(i)
		end do

		nl_cur=nl_new
		!debug write(99,*) ' nl_cur ',nl_cur

	end if

end subroutine reallocate_lbn
!----------------------------------------------------------------------
subroutine reallocate_outer_boundary_arrays(nb_rqst)
    use gb
	implicit none

	real, parameter :: nb_mult=1.5

	integer :: i
	integer :: nb_rqst, nb_new

	integer, allocatable :: obn_tmp(:)	! outer boundary node list


	if(nb_rqst >= no_cur) then  ! reallocate in etc

		nb_new=nint(nb_rqst*nb_mult)

		allocate(obn_tmp(0:nb_new), stat=ialloc)
		call check_alloc(ialloc,'allocate temp outer boundary arrays')
		obn_tmp(:)=0

		! copy current data
		do i=0,no_cur
			obn_tmp(i)	=	obn(i)
		end do

		! destroy arrays
		deallocate(obn)
		! reallocate
		allocate(obn(0:nb_new), stat=ialloc)
		call check_alloc(ialloc,'reallocate outer boundary arrays')

		! copy current data
		do i=0,no_cur
			obn(i)		=	obn_tmp(i)
		end do

		no_cur=nb_new
		!debug write(99,*) ' no_cur ',no_cur

	end if

end subroutine reallocate_outer_boundary_arrays
!----------------------------------------------------------------------
subroutine reallocate_boundary_arrays(na_rqst, nb_rqst)
    use gb
	implicit none

	real, parameter :: nb_mult=1.5
	real, parameter :: na_mult=1.5

	integer :: i, j
	integer :: na_rqst, na_new
	integer :: nb_rqst, nb_new

	integer, allocatable :: nbn_tmp(:)		! # of nodes in list
	integer, allocatable :: bn_tmp(:,:)		! area node list
	real, allocatable :: elength_tmp(:)
	real, allocatable :: y_elength_tmp(:)
	real, allocatable :: stretch_factor_tmp(:)
	integer, allocatable :: ndrop_rate_tmp(:)		! area node list
	logical, allocatable :: hole_tmp(:)
	logical, allocatable :: plot_area_tmp(:)
	integer, allocatable :: area_is_tmp(:)
	integer, allocatable :: nbs_tmp(:)
	integer, allocatable :: bs_tmp(:,:)


	if(nb_rqst >= nb_cur .or. na_rqst >= na_cur) then  ! reallocate in etc

		if(nb_rqst >= nb_cur) then
			nb_new=nint(nb_rqst*nb_mult)
		else
			nb_new=nb_cur
		endif
		if(na_rqst >= na_cur) then
			na_new=nint(na_rqst*na_mult)
		else
			na_new=na_cur
		endif

		allocate(nbn_tmp(na_new),bn_tmp(na_new,0:nb_new), &
			elength_tmp(na_new),y_elength_tmp(na_new), &
			stretch_factor_tmp(na_new),ndrop_rate_tmp(na_new), &
			hole_tmp(na_new),plot_area_tmp(na_new), area_is_tmp(na_new), &
			nbs_tmp(na_new),bs_tmp(na_new,0:nb_new),stat=ialloc)
		call check_alloc(ialloc,'allocate temp boundary arrays')
		nbn_tmp(:)=0
		bn_tmp(:,:)=0
		elength_tmp(:)=0.0
		y_elength_tmp(:)=0.0
		stretch_factor_tmp(:)=0.0
		ndrop_rate_tmp(:)=0.0
		hole_tmp(:)=.false.
		plot_area_tmp(:)=.false.
		area_is_tmp(:)=0
		nbs_tmp(:)=0
		bs_tmp(:,:)=0


		! copy current data
		do i=1,na_cur
			nbn_tmp(i)	=	nbn(i)
			nbs_tmp(i)	=	nbs(i)
			elength_tmp(i)=elength(i)
			y_elength_tmp(i)=y_elength(i)
			stretch_factor_tmp(i)=stretch_factor(i)
			ndrop_rate_tmp(i)=ndrop_rate(i)
			hole_tmp(i)	=	hole(i)
			plot_area_tmp(i)	=	plot_area(i)
			area_is_tmp(i)		=	area_is(i)
			do j=0,nb_cur
				bn_tmp(i,j)		=	bn(i,j)
				bs_tmp(i,j)		=	bs(i,j)
			end do
		end do

		! destroy arrays
		deallocate(nbn, bn, elength, y_elength,  stretch_factor, ndrop_rate, hole, plot_area, area_is, nbs, bs)
		! reallocate
		allocate(nbn(na_new),bn(na_new,0:nb_new), &
			elength(na_new),y_elength(na_new), &
			stretch_factor(na_new),ndrop_rate(na_new), &
			hole(na_new),plot_area(na_new), area_is(na_new), &
			nbs(na_new),bs(na_new,0:nb_new),stat=ialloc)
		call check_alloc(ialloc,'reallocate boundary arrays')
		nbn(:)=0
		bn(:,:)=0
		elength(:)=0.0
		y_elength(:)=0.0
		stretch_factor(:)=2.0
		ndrop_rate(:)=1
		hole(:)=.false.
		plot_area(:)=.false.
		area_is(:)=.false.
		nbs(:)=0
		bs(:,:)=0

		! copy current data
		do i=1,na_cur
			nbn(i)				=	nbn_tmp(i)
			nbs(i)				=	nbs_tmp(i)
			elength(i)		=	elength_tmp(i)
			y_elength(i)		=	y_elength_tmp(i)
			stretch_factor(i)	=	stretch_factor_tmp(i)
			ndrop_rate(i)		=	ndrop_rate_tmp(i)
			hole(i)				=	hole_tmp(i)
			plot_area(i)		=	plot_area_tmp(i)
			area_is(i)			=	area_is_tmp(i)
			do j=0,nb_cur		
				bn(i,j)			=	bn_tmp(i,j)
				bs(i,j)			=	bs_tmp(i,j)
			end do
		end do

		deallocate(nbn_tmp,bn_tmp, elength_tmp, y_elength_tmp,  stretch_factor_tmp, ndrop_rate_tmp, hole_tmp, plot_area_tmp, area_is_tmp, bs_tmp, nbs_tmp)

		nb_cur=nb_new
		! debug write(99,*) ' nb_cur ',nb_cur
		na_cur=na_new
		! debug write(99,*) ' na_cur ',na_cur

	end if

end subroutine reallocate_boundary_arrays
!----------------------------------------------------------------------
subroutine new_obnd_node(nnd,i1)
    use gb
	implicit none

	integer :: nnd, i1

	nnd=nnd+1

	call reallocate_outer_boundary_arrays(nnd)

	obn(nnd)=i1

end subroutine new_obnd_node
!----------------------------------------------------------------------
subroutine new_bnd_node(iarea,nnd,i1)
    use gb
	implicit none

	integer :: nnd, i1, iarea

	nnd=nnd+1

	call reallocate_boundary_arrays(iarea,nnd)

	bn(iarea,nnd)=i1
	nbn(iarea)=nnd

end subroutine new_bnd_node
!----------------------------------------------------------------------
subroutine initialize_boundary_arrays(a_proposed,b_proposed)
	use gb
	implicit none
	integer :: b_proposed
	integer :: a_proposed

	if(b_proposed > nb_cur) nb_cur=b_proposed
	if(b_proposed > no_cur) no_cur=b_proposed
	if(a_proposed > na_cur) na_cur=a_proposed

	allocate(obn(0:nb_cur),nbn(na_cur),bn(na_cur,0:nb_cur), &
		elength(na_cur), y_elength(na_cur), &
		stretch_factor(na_cur), ndrop_rate(na_cur), &
		hole(na_cur), plot_area(na_cur), area_is(na_cur), &
		nbs(na_cur),bs(na_cur,0:nb_cur), stat=ialloc)
	call check_alloc(ialloc,'initial boundary arrays')
	obn(:)=0
	nbn(:)=0
	bn(:,:)=0
	hole(:)=.false.
	elength(:)=0.0
	y_elength(:)=0.0
	stretch_factor(:)=2.0
	ndrop_rate(:)=1
	plot_area(:)=.false. 
	area_is(:)=0 
	nbs(:)=0
	bs(:,:)=0 

end subroutine initialize_boundary_arrays


!----------------------------------------------------------------------
subroutine reallocate_element_arrays(ne_rqst)
    use gb
	implicit none

	real, parameter :: ne_mult=1.5

	integer :: ne_rqst, i, ne_new

	integer, allocatable :: in_tmp(:,:)		! element node lists
	integer, allocatable :: elem_tmp(:)		! element bit setting
	integer, allocatable :: el_area_tmp(:) ! element area number 


	if(ne_rqst >= ne_cur) then  ! reallocate in etc

		ne_new=nint(ne_rqst*ne_mult)

		allocate(in_tmp(ne_new,3),elem_tmp(ne_new), el_area_tmp(ne_new), stat=ialloc)
		call check_alloc(ialloc,'allocate temp element arrays')
		in_tmp(:,:)=0.0d0
		elem_tmp(:)=0.0d0
		el_area_tmp(:)=0

		! copy current data
		do i=1,ne_cur
			in_tmp(i,:)		=	in(i,:)
			elem_tmp(i)			=	elem(i)
			el_area_tmp(i)	=	el_area(i)
		end do

		! destroy arrays
		deallocate(in, elem, el_area, nprop, stderr, drift, residual)
		! reallocate
		allocate(in(ne_new,3),elem(ne_new),el_area(ne_new), &
		nprop(ne_new), stderr(ne_new), drift(ne_new), residual(ne_new), stat=ialloc)
		call check_alloc(ialloc,'reallocate element arrays')

		! copy current data
		do i=1,ne_cur
			in(i,:)		=	in_tmp(i,:)
			elem(i)		=	elem_tmp(i)
			el_area(i)	=	el_area_tmp(i)
		end do

		ne_cur=ne_new
		!debug write(99,*) ' ne_cur ',ne_cur

	end if

end subroutine reallocate_element_arrays
!----------------------------------------------------------------------
subroutine add_element(nel,i1,i2,i3,e_area)
    use gb
	implicit none

	integer :: i1, i2, i3, nel, e_area

	nel=nel+1  ! we are going to make a new element

	call reallocate_element_arrays(nel)

    in(nel,1)=i1
    in(nel,2)=i2
    in(nel,3)=i3
	elem(nel)=0	
	el_area(nel)=e_area		
    call plot_element(nel,dark_grey)

end subroutine add_element
!----------------------------------------------------------------------
subroutine add_element_no_plot(nel,i1,i2,i3,e_area)
    use gb
	implicit none

	integer :: i1, i2, i3, nel, e_area

	nel=nel+1  ! we are going to make a new element

	call reallocate_element_arrays(nel)

    in(nel,1)=i1
    in(nel,2)=i2
    in(nel,3)=i3
	elem(nel)=0	
	el_area(nel)=e_area		

end subroutine add_element_no_plot
!----------------------------------------------------------------------
subroutine initialize_element_arrays(e_proposed)
	use gb
	implicit none

	integer :: e_proposed

	if(e_proposed > ne_cur) ne_cur=e_proposed

	if(allocated(in)) then
		deallocate(in, elem, el_area, nprop, stderr, drift, residual)
	endif

	allocate(in(ne_cur,3),elem(ne_cur),el_area(ne_cur), &
	nprop(ne_cur), stderr(ne_cur), drift(ne_cur), residual(ne_cur), stat=ialloc)
	call check_alloc(ialloc,'initial element arrays')
	in(:,:)=0
	elem(:)=0
	el_area(:)=0 

	! re-allocate but don't need to save contents  
	nprop(:)=0.0
	stderr(:)=0.0
	drift(:)=0.0
	residual(:)=0.0

end subroutine initialize_element_arrays
!----------------------------------------------------------------------
subroutine initialize_node_arrays(n_proposed)
	use gb
	implicit none

	integer :: n_proposed

	if(n_proposed > nn_cur) nn_cur=n_proposed

	if(allocated(x)) then
		deallocate(x,y,node,bc_1,bc_2,bc_3)
	endif

	allocate(x(nn_cur),y(nn_cur),node(nn_cur), &
		bc_1(nn_cur),bc_2(nn_cur),bc_3(nn_cur), stat=ialloc)
	call check_alloc(ialloc,'initial coordinate arrays')
	x(:)=0
	y(:)=0
	node(:)=0 
	bc_1(:)=0 
	bc_2(:)=0 
	bc_3(:)=0 

end subroutine initialize_node_arrays
!----------------------------------------------------------------------
subroutine reallocate_node_arrays(nn_rqst)
    use gb
	implicit none

	real, parameter :: nn_mult=1.5
	integer :: nn_new

	integer :: nn_rqst, i

	real(dr),allocatable :: x_tmp(:)		! x coordinates
	real(dr),allocatable :: y_tmp(:)		! y coordinates
	integer, allocatable :: node_tmp(:) ! node bit set array 
    real,allocatable	:: bc_1_tmp(:)  ! 1st-type bc
	real,allocatable	:: bc_2_tmp(:)  ! 2nd-type bc
	real,allocatable	:: bc_3_tmp(:)	! 3rd-type bc

	if(nn_rqst >= nn_cur) then  ! reallocate x, y, node

		nn_new=nint(nn_rqst*nn_mult)

		allocate(x_tmp(nn_new),y_tmp(nn_new), node_tmp(nn_new), &
			bc_1_tmp(nn_new),bc_2_tmp(nn_new),bc_3_tmp(nn_new), stat=ialloc)
		call check_alloc(ialloc,'allocate temp node arrays')
		x_tmp(:)=0.0d0
		y_tmp(:)=0.0d0
		node_tmp(:)=0
		bc_1_tmp(:)=0.0 
		bc_2_tmp(:)=0.0 
		bc_3_tmp(:)=0.0

		! copy current data
		do i=1,nn_cur
			x_tmp(i)	=	x(i)
			y_tmp(i)	=	y(i)
			node_tmp(i)	=	node(i)
			bc_1_tmp(i)	=	bc_1(i)
			bc_2_tmp(i)	=	bc_2(i)
			bc_3_tmp(i)	=	bc_3(i)
		end do

		! destroy arrays
		deallocate(x,y,node,bc_1,bc_2,bc_3)
		! reallocate
		allocate(x(nn_new),y(nn_new), node(nn_new),&
			bc_1(nn_new),bc_2(nn_new),bc_3(nn_new), stat=ialloc)
		call check_alloc(ialloc,'reallocate node arrays')

		! copy current data
		do i=1,nn_cur
			x(i)		=	x_tmp(i)
			y(i)		=	y_tmp(i)
			node(i)		=	node_tmp(i)
			bc_1(i)		=	bc_1_tmp(i)	
			bc_2(i)		=	bc_2_tmp(i)	
			bc_3(i)		=	bc_3_tmp(i)	
		end do

		nn_cur=nn_new
		!debug write(99,*) ' nn_cur ',nn_cur

	end if

end subroutine reallocate_node_arrays
!----------------------------------------------------------------------
subroutine new_node(nnd,xnew,ynew)
    use gb
	implicit none

	integer :: nnd
	real(dr) :: xnew, ynew

	nnd=nnd+1

	call reallocate_node_arrays(nnd)

	x(nnd)=xnew
	y(nnd)=ynew
	node(nnd)=0			
	bc_1(nnd)		=	0.0
	bc_2(nnd)		=	0.0	
	bc_3(nnd)		=	0.0	

	!debug write(99,*) ' new node ',nnd,x(nnd),y(nnd)   

end subroutine new_node
!----------------------------------------------------------------------
subroutine gen_uni_bnodes
	use gb
	implicit none

	integer :: i, n1, n2 !, i1
	real(dr) :: x1, y1, x2, y2, d, rmu1_cur, rmu2_cur, rmu1, rmu2, del_rmu1, del_rmu2, rmu_el

	integer :: nseg_old
	real(dr), allocatable :: size_nde(:)  ! smallest element size (seg length or elength) at a node 

	allocate(size_nde(nn), stat=ialloc)
	call check_alloc(ialloc,'gen_uni_bnodes work arrays')

	size_nde(:)=1.e20  ! array assignment

	!if(.not. plan_view) then
	!	scr_ratio=elength(1)/y_elength(1) 
	!	do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
	!		y(i)=y(i)*scr_ratio 
	!	end do 
	!	gymax=gymax*scr_ratio 
	!	call plot_defaults 
	!	call screen_scale 
	!	call do_screen_plot 
	!end if


	call calc_segments

	! set array size_nde
	do i=1,nseg
		n1=seg_node(i,1)
		n2=seg_node(i,2)
		d=sqrt((x(n2)-x(n1))**2+(y(n2)-y(n1))**2)

		size_nde(n1)=min(size_nde(n1),d)   					! segment length
		size_nde(n1)=min(size_nde(n1),elength(seg_area(i,1)))	! target length	
		if(seg_area(i,2) /= 0) size_nde(n1)=min(size_nde(n1),elength(seg_area(i,2)))	! target length area 2	

		size_nde(n2)=min(size_nde(n2),d)   					! segment length
		size_nde(n2)=min(size_nde(n2),elength(seg_area(i,1)))	! target length	
		if(seg_area(i,2) /= 0) size_nde(n2)=min(size_nde(n2),elength(seg_area(i,2)))	! target length area 2	
	end do


	
	! loop over segments and satisfy elength, inserting nodes as necessary 
	nseg_old=nseg
	seg_old_loop: do i=1,nseg_old
		n1=seg_node(i,1)
		n2=seg_node(i,2)
		x1=x(n1)
		y1=y(n1)
		x2=x(n2)
		y2=y(n2)
		d=sqrt((x2-x1)**2+(y2-y1)**2)
        rmu1=size_nde(n1)/d	  ! length factor at n1
        rmu2=size_nde(n2)/d	  ! length factor at n2
		if(rmu1>.6 .and. rmu2>.6) cycle

		! enforce elength as maximum size
		rmu_el=elength(seg_area(i,1))/d
		stretch=stretch_factor(seg_area(i,1))
		if(seg_area(i,2) /= 0) then
			rmu_el=min(rmu_el,elength(seg_area(i,2))/d)	! rmu_el max for elength
			stretch=min(stretch,stretch_factor(seg_area(i,2)))
		end if
		
		!i1=nn+1
        ! from node 1 towards centre
		rmu1_cur=0.0
		del_rmu1=min(rmu_el,rmu1*stretch*.707)

		! from node 2 towards centre
		rmu2_cur=1.0
		del_rmu2=min(rmu_el,rmu2*stretch*.707)


		add_nodes: do 
			if(del_rmu1 < del_rmu2) then ! try adding from node 1
				if(rmu2_cur-rmu1_cur < del_rmu1*1.5) exit add_nodes
				rmu1_cur=rmu1_cur+del_rmu1
				call new_node(nn,x1*(1.0-rmu1_cur)+x2*rmu1_cur,y1*(1.0-rmu1_cur)+y2*rmu1_cur)
				call draw_node(nn,red,sn_sz)
				call update_bnodes(n1,n2,nn)
				n1=nn
				del_rmu1=min(rmu_el,del_rmu1*stretch*.707)
			else ! try adding from node 2
				if(rmu2_cur-rmu1_cur < del_rmu2*1.5) exit add_nodes
				rmu2_cur=rmu2_cur-del_rmu2
				call new_node(nn,x1*(1.0-rmu2_cur)+x2*rmu2_cur,y1*(1.0-rmu2_cur)+y2*rmu2_cur)
				call draw_node(nn,red,sn_sz)
				call update_bnodes(n1,n2,nn)
				n2=nn
				del_rmu2=min(rmu_el,del_rmu2*stretch*.707)
			endif
		end do add_nodes
		
	end do seg_old_loop

	deallocate(size_nde)

	!if(.not. plan_view) then
	!	scr_ratio=elength(1)/y_elength(1) 
	!	do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
	!		y(i)=y(i)/scr_ratio 
	!	end do 
	!	gymax=gymax/scr_ratio 
	!	call plot_defaults 
	!	call screen_scale 
	!	call do_screen_plot 
	!end if

	!continue

end subroutine gen_uni_bnodes
!----------------------------------------------------------------------
subroutine update_area_boundary(narea,un,new)
	use gb
	implicit none 

	integer :: i, k, narea, un, new

	do i=1,nbn(narea)
		if(bn(narea,i).eq.new) then
			return
		endif
		if(bn(narea,i).eq.un) then
			k=i
		endif
	end do

	call reallocate_boundary_arrays(narea,nbn(narea)+1)

	if(k.eq.nbn(narea)) then
		bn(narea,0)=new
	endif
	do  i=nbn(narea),k+1,-1
		bn(narea,i+1)=bn(narea,i)
	end do
	bn(narea,k+1)=new
	nbn(narea)=nbn(narea)+1

end subroutine update_area_boundary
!----------------------------------------------------------------------
subroutine update_outer_boundary(un,new)
	use gb
	implicit none 

	integer :: i, k, un, new

	do i=1,onbn
		if(obn(i).eq.new) then
			return
		endif
		if(obn(i).eq.un) then
			k=i
		endif
	end do

	call reallocate_outer_boundary_arrays(onbn+1)

	if(k.eq.onbn) then
		obn(0)=new
	endif
	do i=onbn,k+1,-1
		obn(i+1)=obn(i)
	end do
	obn(k+1)=new
	onbn=onbn+1

end subroutine update_outer_boundary
!----------------------------------------------------------------------
subroutine gen_convex(reg)
	use gb
	implicit none

	integer :: i, lev, nng, ii, pass
	real(dr) :: crit_angle, des_angle, phi, aa1, ab1, aa2, ab2, aspect
	real :: fac
	real(dr) :: d1, d2, d3
	integer :: reg
	logical :: node_inside

	!integer :: ne_old

	nl_cur=nb_cur

	allocate(lbn(0:nl_cur),stat=ialloc)
	call check_alloc(ialloc,'gen_convex lbn')


	stuck=.false.

	ncount_grade=0

	do i=0,nbn(reg)
		lbn(i)=bn(reg,i)
	end do      

	eleng=elength(reg)
	stretch=stretch_factor(reg)
	ndrop=ndrop_rate(reg)
	
	lnbn=nbn(reg)
	lev=1
	crit_angle=150.0
	des_angle=110.
	aspect=.05
	i=1
	pass=0
	sn=lbn(0)

	!ne_old=ne


	do
		call IWinOutStringXY(2,2,'Pass:')
		call IWinOutIntegerXY(14,2,pass,7)
		call IWinOutStringXY(2,3,'des_angle:')
		call IWinOutdoubleXY(14,3,des_angle,frmt(nfrmt_gen))
		call IWinOutStringXY(2,4,'aspect:')
		call IWinOutdoubleXY(14,4,aspect,frmt(nfrmt_gen))

		! compute the incidences of the nodes +/- 2 from nd
		iad(0)=i	
		iad(-1)=i-1
		if(i.eq.1) then
			iad(-2)=lnbn-1
		else
			iad(-2)=i-2
		endif
		if(i.eq.lnbn-1) then
			iad(1)=lnbn
			iad(2)=1
		else if(i.eq.lnbn) then
			iad(1)=1
			iad(2)=2
		else
			iad(1)=i+1
			iad(2)=i+2
		endif
		usn2=lbn(iad(-2))
		usn=lbn(iad(-1))
		nd=lbn(i)

		!call IGrPlotMode('E') 
		!call draw_node(nd,yellow,sn_sz/3.)
		!call IGrPlotMode('N') 
		!call key_pause

		dsn=lbn(iad(1))
		dsn2=lbn(iad(2))
		call int_angle_nng(usn,nd,dsn,crit_angle,des_angle,phi,nng)
		if (phi.lt.185.0)then
			select case (nng)
			case (0)
				call check_node_in_el(node_inside)	
				if(.not. node_inside) then
					call nng_0(reg,i,des_angle,aspect)
				else
					!write(99,*) 'abort nng node inside el'
				endif
			case (1)
				if(do_grade) then
					call krig_point(x(nd),y(nd),fac,d1,d2,d3)
				else
					fac=1.
				endif
				call nng_1(reg,fac,i)
			case (2)
				if(do_grade) then
					call krig_point(x(nd),y(nd),fac,d1,d2,d3)
				else
					fac=1.
				endif
				call nng_2(reg,fac,i)
			end  select
		else
			if(stuck) then
				call fix_stuck(reg,fac,i)
			endif
		endif

		i=i+1
		if(i.gt.lnbn) then
			i=1
			pass=pass+1
			!call key_pause
			!if(ne_old == ne) then
			!	write(99,*) ' no new elements on pass ',pass
			!else
			!	write(99,*) 'pass ',pass,' new el ',ne-ne_old
			!	ne_old=ne
			!endif
		endif

		if(nd.eq.sn) then
			if(.not. stuck) then
				stuck=.true.
			else
				if(des_angle >= 180.) then
					open(97,file='test.dig',status='unknown')
					write(97,*) 'stuck data'
					write(97,*) '.true.'
					write(97,*) ' -999. -999.'
					do ii=1,lnbn
						write(97,*) x(lbn(ii)),y(lbn(ii))
					end do
					write(97,*) ' -999. -999.'
					close(97)
					call IWinOutStringXY(2,1,'Stuck in area:')
					call key_pause
					deallocate(lbn)
					abort=.true.
					return
				endif
				des_angle=min(180.,des_angle+5.)
				aspect=max(.01,aspect-.01)
			endif
		endif


		!if(lnbn < 6) then
		!	continue
		!end if
		if(lnbn <= 4) exit  

	end do

	if(lnbn.eq.3) then
		i=2
		nd=lbn(i)
		dsn=lbn(i+1)
		usn=lbn(i-1)
		call add_element(ne,nd,dsn,usn,reg)
	else
		da1=lbn(1)
		db1=lbn(2)
		da2=lbn(3)
		db2=lbn(4)
		call int_angle(x(db2),y(db2),x(da1),y(da1),x(db1),y(db1),aa1)
		call int_angle(x(da1),y(da1),x(db1),y(db1),x(da2),y(da2),ab1)
		call int_angle(x(db1),y(db1),x(da2),y(da2),x(db2),y(db2),aa2)
		call int_angle(x(da2),y(da2),x(db2),y(db2),x(da1),y(da1),ab2)
		if(aa1+aa2.gt.ab1+ab2) then
			call add_element(ne,da1,db1,da2,reg)
			call add_element(ne,da1,da2,db2,reg)
		else
			call add_element(ne,da1,db1,db2,reg)
			call add_element(ne,db1,da2,db2,reg)
		endif
	endif

	deallocate(lbn)

end subroutine gen_convex
!----------------------------------------------------------------------
subroutine check_node_in_el(node_inside)	
	use gb
	implicit none

	integer :: j
	real(dr) :: f1, f2, f3
	logical :: node_inside

	node_inside=.false.

	! loop over boundary nodes between dsn and usn
	j=iad(2)
	do
		f1=(y(lbn(j))-y(nd))*(x(dsn)-x(nd))-(x(lbn(j))-x(nd))*(y(dsn)-y(nd))
		if (f1.gt.1e-10) then
			f2=(y(lbn(j))-y(dsn))*(x(usn)-x(dsn))-(x(lbn(j))-x(dsn))*(y(usn)-y(dsn))
			if (f2.gt.1.e-10) then
				f3=(y(lbn(j))-y(usn))*(x(nd)-x(usn))-(x(lbn(j))-x(usn))*(y(nd)-y(usn))
				if (f3.gt.1.e-10) then
					node_inside=.true.
				endif
			endif
		endif
		j=j+1
		if(j.ge.lnbn) j=0
		if (lbn(j) == usn .or. node_inside) exit
	end do

end subroutine check_node_in_el
!----------------------------------------------------------------------
subroutine nng_0(reg,i,des_angle,aspect)
	use gb
	implicit none

	integer :: i, j
	real(dr) :: des_angle, aspect,olap, d, du, dd
	logical :: overlap
	integer ::reg

	! check for grid overlap
	overlap=.false.
	olap=0.
	j=iad(2)
	if(j.ge.lnbn) j=0
	olap1: do
		call check_olap(usn,dsn,lbn(j),lbn(j+1),olap,overlap)
		j=j+1
		if(j.ge.lnbn) j=0
		if (j.eq.iad(-2) .or. overlap) exit olap1
	end do olap1

	if (.not. overlap) then
		! skip if a neighbouring segment length is much smaller than  proposed one
		d=sqrt((x(usn)-x(dsn))**2 + (y(usn)-y(dsn))**2)  
		du=sqrt((x(usn)-x(usn2))**2 + (y(usn)-y(usn2))**2)/d  
		dd=sqrt((x(dsn)-x(dsn2))**2 + (y(dsn)-y(dsn2))**2)/d  
		
		if(lnbn > 5 .and. (du < aspect .or. dd < aspect)) then
			!write(99,*) 'abort nng aspect'
			return
		endif

		if(i.eq.lnbn) then
			lnbn=lnbn-1
			lbn(0)=lbn(lnbn)
		else
			lnbn=lnbn-1
			do j=i,lnbn
				lbn(j)=lbn(j+1)
			end do
		endif

		call add_element(ne,nd,dsn,usn,reg)
		sn=usn
		des_angle=110.0
		aspect=.05
		stuck=.false.
		i=i-1
	else
		!write(99,*) 'abort nng overlap'

	endif

end subroutine nng_0
!----------------------------------------------------------------------
subroutine nng_1(reg,fac,i)
	use gb
	implicit none

	integer :: i, j, k
	logical :: overlap, in_ob
	real(dr) :: olap
	real :: fac

	real(dr) :: a1x,a1y,a2x,a2y
	integer reg

	olap=0.5
	call gen_node(x(usn),y(usn),x(nd),y(nd),a1x,a1y,fac)
	call gen_node(x(nd),y(nd),x(dsn),y(dsn),a2x,a2y,fac)
	call new_node(nn,(a1x+a2x)/2.0,(a1y+a2y)/2.0)

	! check for grid overlap
	overlap=.false.
	j=iad(2)
	if(j.ge.lnbn) j=0
	olap1: do
		call check_olap(dsn,nn,lbn(j),lbn(j+1),olap,overlap)
		j=j+1
		if(j.ge.lnbn) j=0
		if (j.eq.iad(-1) .or. overlap) exit olap1
	end do olap1

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		olap2: do
			call check_olap(usn,nn,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j.eq.iad(-2) .or. overlap) exit olap2
		end do olap2
	endif

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		olap3: do
			call check_olap(nd,nn,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j.eq.iad(-1) .or. overlap) exit
		end do olap3
	endif


	if(.not. overlap) then
		if(.not. in_ob(x(nn),y(nn))) then
			call mess_laf 
			call IWinOpen(nwx,nwy,60,8) 
			call IWinOutCentre(2,  & 
			'Error during grid generation') 
			call IWinOutCentre(4,  & 
			'A node was generated outside outer boundary. See file:') 
			call IWinOutCentre(5,cur_prefix(:flen)//'.bad_area') 

			ofile=cur_prefix(:flen)//'.bad_area' 
			open(98,file=ofile,status='unknown') 
			write(98,*) 'While filling area ',reg,' a node was generated outside the outer boundary'
			write(98,*) 'number of subarea boundary nodes ',nbn(reg)
			write(98,*) ' node list:'
			do k=1,nbn(reg)
				write(98,*) bn(reg,k)
			end do
			close(98)

			call IWinOutCentre(7,'Press any key to continue') 
			call key_pause 
			call IWinClose(1) 
			stop
		endif

		sn=usn
		lbn(i)=nn
		if(i.eq.lnbn) lbn(0)=nn
		call add_element(ne,nd,nn,usn,reg)
		call add_element(ne,nd,dsn,nn,reg)
		i=i+1
		!if(i.gt.lnbn) i=i-1
	else
		!     call draw_node(nd,blue,sn_sz)
		!call key_pause
		!write(99,*) ' des_angle',des_angle
		!write(99,*) ' node triplet',usn,nd,dsn
		!write(99,*) ' reject because of overlap'
		nn=nn-1
		!write(99,*) 'abort nng_1 overlap'
		!call nng_0
	endif

end subroutine nng_1
!----------------------------------------------------------------------
subroutine gen_node(x1,y1,x2,y2,xval,yval,fac)
    use gb
	implicit none

    real(dr) :: x1,y1,x2,y2,xval,yval,xp,yp,dp
    real(dr) :: side, e_fac
    real :: fac
    !
    side=sqrt((x1-x2)**2+(y1-y2)**2)
    xp=0.5*(x1+x2)
    yp=0.5*(y1+y2)
    e_fac=eleng*fac/side
    if(e_fac > 1.0) then  ! grade larger
        e_fac=min(e_fac,stretch)
    else                  ! grade smaller
        e_fac=max(e_fac,1.0/stretch)
    endif
    dp=sqrt(side*side-side*side/4.0)*.707
    xval=xp-dp*e_fac/(side/2.0)*(yp-y1)
    yval=yp+dp*e_fac/(side/2.0)*(xp-x1)

end subroutine gen_node
!----------------------------------------------------------------------
subroutine nng_2(reg,fac,i)
	use gb
	implicit none

	integer :: i,j, k
	real(dr) :: olap
	real :: fac
	logical :: overlap, in_ob
	real(dr) :: a1x,a1y,a2x,a2y
	integer :: reg

	olap=0.5
	call gen_node(x(usn),y(usn),x(nd),y(nd),a1x,a1y,fac)
	call gen_node(x(nd),y(nd),x(dsn),y(dsn),a2x,a2y,fac)
	call new_node(nn,a1x,a1y)
	call new_node(nn,a2x,a2y)

	! check for grid overlap
	overlap=.false.
	j=iad(2)
	if(j.ge.lnbn) j=0
	olap1: do
		call check_olap(dsn,nn,lbn(j),lbn(j+1),olap,overlap)
		j=j+1
		if(j.ge.lnbn) j=0
		if (j.eq.iad(-1) .or. overlap) exit olap1
	end do olap1

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		olap2: do
			call check_olap(usn,nn-1,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j.eq.iad(-2) .or. overlap) exit olap2
		end do olap2
	endif

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		olap3: do
			call check_olap(nd,nn,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j.eq.iad(-1) .or. overlap) exit olap3
		end do olap3
	endif

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		olap4: do
			call check_olap(nd,nn-1,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j.eq.iad(-1) .or. overlap) exit olap4
		end do olap4
	endif

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		olap5: do
			call check_olap(nn,nn-1,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j.eq.iad(-1) .or. overlap) exit olap5
		end do olap5
	endif


	if(.not. overlap) then
		if(.not. in_ob(x(nn),y(nn)) .or. .not. in_ob(x(nn-1),y(nn-1))) then
			call mess_laf 
			call IWinOpen(nwx,nwy,60,8) 
			call IWinOutCentre(2,  & 
			'Error during grid generation') 
			call IWinOutCentre(4,  & 
			'A node was generated outside outer boundary. See file:') 
			call IWinOutCentre(5,cur_prefix(:flen)//'.bad_area') 

			ofile=cur_prefix(:flen)//'.bad_area' 
			open(98,file=ofile,status='unknown') 
			write(98,*) 'While filling area ',reg,' a node was generated outside the outer boundary'
			write(98,*) 'number of subarea boundary nodes ',nbn(reg)
			write(98,*) ' node list:'
			do k=1,nbn(reg)
				write(98,*) bn(reg,k)
			end do
			close(98)

			call IWinOutCentre(7,'Press any key to continue') 
			call key_pause 
			call IWinClose(1) 
			stop
		endif


		call reallocate_lbn(lnbn+1)
		sn=usn
		if(i.eq.lnbn) then
			lbn(0)=nn
		else
			do j=lnbn,i+1,-1
				lbn(j+1)=lbn(j)
			end do
		endif
		lnbn=lnbn+1
		lbn(i)=nn-1
		lbn(i+1)=nn
		call add_element(ne,nd,nn-1,usn,reg)
		call add_element(ne,nd,nn,nn-1,reg)
		call add_element(ne,nd,dsn,nn,reg)
		!call key_pause
	else
		nn=nn-2
		!write(99,*) 'abort nng_2 overlap'
	endif

end subroutine nng_2
!----------------------------------------------------------------------
subroutine fix_stuck(reg,fac,i)
	use gb
	implicit none
	
	integer :: i,j
	real(dr) :: olap
	real :: fac
	logical :: overlap
	real(dr) :: a1x,a1y,a2x,a2y
	integer :: reg

	olap=0.8
	call gen_node(x(usn),y(usn),x(nd),y(nd),a1x,a1y,fac)
	call gen_node(x(nd),y(nd),x(dsn),y(dsn),a2x,a2y,fac)
	call new_node(nn,a1x,a1y)
	call new_node(nn,a2x,a2y)

	! check for grid overlap
	overlap=.false.
	j=iad(2)
	if(j.ge.lnbn) j=0
	do 
		call check_olap(dsn,nn,lbn(j),lbn(j+1),olap,overlap)
		j=j+1
		if(j.ge.lnbn) j=0
		if (j == iad(-1) .or. overlap) exit
	end do

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		do
			call check_olap(usn,nn-1,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j == iad(-2) .or. overlap) exit
		end do
	endif

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		do
			call check_olap(nn,nn-1,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j == iad(-1) .or. overlap) exit
		end do
	endif

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		do
			call check_olap(nd,nn-1,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j == iad(-1) .or. overlap) exit
		end do
	endif

	if(.not.overlap) then
		j=iad(1)
		if(j.ge.lnbn) j=0
		do
			call check_olap(nd,nn,lbn(j),lbn(j+1),olap,overlap)
			j=j+1
			if(j.ge.lnbn) j=0
			if (j == iad(-1) .or. overlap) exit
		end do
	endif

	if(.not. overlap) then
		sn=dsn
		lbn(i)=nn-1
		lnbn=lnbn+1
		do j=lnbn,i+2,-1
			lbn(j)=lbn(j-1)
		end do
		lbn(i+1)=nn
		if(i.eq.lnbn) lbn(0)=nn
		call add_element(ne,nd,nn-1,usn,reg)
		call add_element(ne,nd,nn,nn-1,reg)
		call add_element(ne,nd,dsn,nn,reg)
		stuck=.false.
	else
		nn=nn-2
		!write(99,*) 'abort fix_stuck_1 overlap'
	endif

end subroutine fix_stuck
!----------------------------------------------------------------------
subroutine check_olap(i1,i2,i3,i4,olap,overlap)
    use gb
	implicit none

	integer :: i1, i2, i3, i4
    logical :: overlap
    real(dr) :: del,rmu,rmu2,xin,yin, olap
    !
    del=(x(i2)-x(i1))*(y(i3)-y(i4))-(y(i2)-y(i1))*(x(i3)-x(i4))
    if (abs(del).gt.0.0) then
        rmu=((y(i3)-y(i4))*(x(i3)-x(i1))-(x(i3)-x(i4))*(y(i3)-y(i1)))/del
        if (rmu.ge.0.0 .and. rmu.le.1.0+olap) then
            xin=rmu*x(i2)+(1.0-rmu)*x(i1)
            yin=rmu*y(i2)+(1.0-rmu)*y(i1)
            if (abs(x(i3)-x(i4)).gt.0.0) then
                rmu2=(xin-x(i4))/(x(i3)-x(i4))
            else
                rmu2=(yin-y(i4))/(y(i3)-y(i4))
            endif
            if (rmu2.ge.0.0 .and. rmu2.le.1.0) then
                overlap=.true.
            endif
        endif
    endif

end subroutine check_olap
!----------------------------------------------------------------------
subroutine int_angle(x1,y1,x0,y0,x2,y2,phi)
    use gb
	implicit none

    real(dr) :: x1,y1,x0,y0,x2,y2,xr,yr,phi
	real(dr) :: theta1, theta2, fxy

    xr=x1-x0
    yr=y1-y0
    if (xr.lt.0.0) then
        if(abs(yr).gt.0.0) then
            theta1=180.0+atan(yr/xr)*180.0/PI
        else
            theta1=180.0
        endif
    else if (xr.gt.0.0) then
        if(yr.gt.0.0) then
            theta1=atan(yr/xr)*180.0/PI
        else if (yr.lt.0.0) then
            theta1=360.0+atan(yr/xr)*180.0/PI
        else
            theta1=0.0
        endif
    else
        if(yr.gt.0.0) then
            theta1=90.0
        else
            theta1=270.0
        endif
    endif

    xr=x2-x0
    yr=y2-y0
    if (xr.lt.0.0) then
        if(abs(yr).gt.0.0) then
            theta2=180.0+atan(yr/xr)*180.0/PI
        else
            theta2=180.0
        endif
    else if (xr.gt.0.0) then
        if(yr.gt.0.0) then
            theta2=atan(yr/xr)*180.0/PI
        else if (yr.lt.0.0) then
            theta2=360.0+atan(yr/xr)*180.0/PI
        else
        theta2=0.0
        endif
    else
        if(yr.gt.0.0) then
            theta2=90.0
        else
            theta2=270.0
        endif
    endif

    fxy=(x2-x1)*(y0-y1)-(y2-y1)*(x0-x1)
    phi=abs(theta1-theta2)
    if (fxy.lt.0.0) then
        if(phi.gt.180.0) then
            phi=360.0-phi
        endif
    else
        if(phi.lt.180.0) then
            phi=360.0-phi
        endif
    endif

end subroutine int_angle
!----------------------------------------------------------------------
subroutine int_angle_nng(n1,n0,n2,crit_angle,des_angle,phi,nng)
    use gb

    integer :: n1, n0, n2, nng
    real(dr) :: x1,y1,x2,y2,x0,y0,xr,yr
	real(dr) :: theta1, theta2, fxy, phi, des_angle, crit_angle, s1, s2, savg

    x1=x(n1)
    y1=y(n1)
    x0=x(n0)
    y0=y(n0)
    x2=x(n2)
    y2=y(n2)

    xr=x1-x0
    yr=y1-y0
    if (xr.lt.0.0) then
        if(abs(yr).gt.0.0) then
            theta1=180.0+atan(yr/xr)*180.0/PI
        else
            theta1=180.0
        endif
    else if (xr.gt.0.0) then
        if(yr.gt.0.0) then
            theta1=atan(yr/xr)*180.0/PI
        else if (yr.lt.0.0) then
            theta1=360.0+atan(yr/xr)*180.0/PI
        else
            theta1=0.0
        endif
    else
        if(yr.gt.0.0) then
            theta1=90.0
        else
            theta1=270.0
        endif
    endif

    xr=x2-x0
    yr=y2-y0
    if (xr.lt.0.0) then
        if(abs(yr).gt.0.0) then
            theta2=180.0+atan(yr/xr)*180.0/PI
        else
            theta2=180.0
        endif
    else if (xr.gt.0.0) then
        if(yr.gt.0.0) then
            theta2=atan(yr/xr)*180.0/PI
        else if (yr.lt.0.0) then
            theta2=360.0+atan(yr/xr)*180.0/PI
        else
            theta2=0.0
        endif
    else
        if(yr.gt.0.0) then
            theta2=90.0
        else
            theta2=270.0
        endif
    endif

    fxy=(x2-x1)*(y0-y1)-(y2-y1)*(x0-x1)
    phi=abs(theta1-theta2)
    if (fxy.lt.0.0) then
        if(phi.gt.180.0) then
            phi=360.0-phi
        endif
    else
        if(phi.lt.180.0) then
            phi=360.0-phi
        endif
    endif

    if(phi <= des_angle) then
        nng=0
    else if(phi <= crit_angle) then
        nng=1
    else if(phi <= 185.) then
        nng=2
    endif

    if(nng == 2) then
        s1=sqrt((x1-x0)**2+(y1-y0)**2)
        s2=sqrt((x2-x0)**2+(y2-y0)**2)
        savg=(s1+s2)/2.0
        if(savg < eleng*.75) then
            ncount_grade=ncount_grade+1
            if(ncount_grade >= ndrop) then
                nng=1
                ncount_grade=0
            endif
        endif
    endif

end subroutine int_angle_nng
!----------------------------------------------------------------------
subroutine update_bnodes(i1,i2,new)
	use gb
	implicit none

	integer :: i,j,k, i1, i2, new

	!     this routine loops over the boundary nodes of each area and if it
	!     finds i1 and i2 then it inserts node new in the area boundary list and
	!     sets the node new any_bndy flag. if area 0 or hole then sets the node
	!     new out_bndy flag.

	call clear(node(new),any_bndy)
	call clear(node(new),out_bndy)
	call set(node(new),b_2nd_type)
	bc_2(new)=0.0

	do k=0,onbn  ! loop over outer boundary
		if(i1.eq.obn(k) .and. i2.eq.obn(k+1) .or. i2.eq.obn(k) .and. i1.eq.obn(k+1)) then
			call reallocate_outer_boundary_arrays(onbn+1)
			! update outer boundary flag and boundary condition if necessary
			if(j.eq.0 .or. hole(j)) then
				call set(node(new),out_bndy)
			endif
			call set(node(new),any_bndy)
			! insert it in the list
			do i=onbn,k+1,-1
				obn(i+1)=obn(i)
			end do
			onbn=onbn+1
			obn(k+1)=new
			exit
		endif
	end do

	do j=1,area
		do k=0,nbn(j)-1  ! loop over area j boundary
			if(i1.eq.bn(j,k) .and. i2.eq.bn(j,k+1) .or. i2.eq.bn(j,k) .and. i1.eq.bn(j,k+1)) then
				call reallocate_boundary_arrays(j,nbn(j)+1)
				! update outer boundary flag and boundary condition if necessary
				if(hole(j)) then
					call set(node(new),out_bndy)
				endif
				call set(node(new),any_bndy)
				! insert it in the list
				do i=nbn(j),k+1,-1
					bn(j,i+1)=bn(j,i)
				end do
				nbn(j)=nbn(j)+1
				bn(j,k+1)=new
				exit
			endif
		end do
	end do

end subroutine update_bnodes
!----------------------------------------------------------------------
subroutine propose_drop_node(nd1,nd2,dropped)
	use gb
	implicit none

	integer :: i, j, k, nd1, nd2, pos_1, pos_2

	logical ::  has_1, has_2, dropped

	dropped=.false.
	
	!write(99,*) ' '
	!write(99,*) ' before propose_drop_node nn ',nn
	!write(99,*) ' onbn ',onbn
	!write(99,*) (obn(i),i=0,onbn)
	!do j=1,area
	!	write(99,*) ' area nbn ',j,nbn(j)
	!	write(99,*) (bn(j,i),i=0,nbn(j))
	!end do

	!write(99,*) 'proposed to drop one of ',nd1,nd2  

	!call do_screen_plot
	!call key_pause

	! first check outer boundary with 3 boundary nodes for the case where both nodes are present
	if(onbn == 3) then
		has_1=.false.
		has_2=.false.
		do i=1,onbn
			if (obn(i).eq.nd1) then
				has_1=.true.
			endif
			if (obn(i).eq.nd2) then
				has_2=.true.
			endif
		end do

		if(has_1 .and. has_2) then
			!write(99,*) 'both nodes in outer boundary which only has 3 nodes '
			!write(99,*) 'exit routine '
			return
		endif
	endif


	! first check all areas with 3 boundary nodes for the case where both nodes are present
	do k=1,area
		if(nbn(k) == 3) then
			has_1=.false.
			has_2=.false.
			do i=1,nbn(k)
				if (bn(k,i).eq.nd1) then
					has_1=.true.
				endif
				if (bn(k,i).eq.nd2) then
					has_2=.true.
				endif
			end do

			if(has_1 .and. has_2) then
				!write(99,*) 'both nodes in area ',k, ' which only has 3 boundary nodes '
				!write(99,*) 'exit routine '
				return
			endif
		endif
	end do

	do k=1,area
		has_1=.false.
		has_2=.false.
		do i=1,nbn(k)
			if (bn(k,i).eq.nd1) then
				has_1=.true.
				pos_1=i
			endif
			if (bn(k,i).eq.nd2) then
				has_2=.true.
				pos_2=i
			endif
		end do


		if(has_1 .and. has_2) then   ! Has both so delete nd2 from list and reduce nbn(k) by 1
			if(pos_2 < nbn(k)) then
				do j=pos_2,nbn(k)-1
					bn(k,j)=bn(k,j+1)
					!write(99,*) 'j bn(k,j) ', j,bn(k,j) 
				end do
			endif
			bn(k,nbn(k))=0  ! zero old entry
			nbn(k)=nbn(k)-1
			bn(k,0)=bn(k,nbn(k))
		else if(has_1 .and. .not. has_2) then
			! keeping nd1 so do nothing
		else if(has_2 .and. .not. has_1) then
			bn(k,pos_2)=nd1  ! replace nd2 with nd1 in boundary list
		endif
               
	end do

	! node nd1 is moved to the midpoint of nd1--nd2
	x(nd1)=(x(nd1)+x(nd2))/2.
	y(nd1)=(y(nd1)+y(nd2))/2.

	!write(99,*) 'nd1 x y ', nd1,x(nd1),y(nd1)
	
	! node nd2 is now moved to nn 
	x(nd2)=x(nn)
	y(nd2)=y(nn)

	!write(99,*) 'nd2 x y ', nd2,x(nd2),y(nd2)
	
	! if an area boundary list contained node nn, it is now renumbered to nd2
	do k=1,area
		do i=0,nbn(k)
			if (bn(k,i).eq.nn) then 
				bn(k,i)=nd2         ! update boundary node list
				if(.not. check(node(nn),chosen)) then
					call clear(node(nd2),chosen)
				endif
			endif
		end do
	end do      


	has_1=.false.
	has_2=.false.
	do i=1,onbn
		if (obn(i).eq.nd1) then
			has_1=.true.
			pos_1=i
		endif
		if (obn(i).eq.nd2) then
			has_2=.true.
			pos_2=i
		endif
	end do


	if(has_1 .and. has_2) then   ! Has both so delete nd2 from list and reduce nbn(k) by 1
		if(pos_2 < onbn) then
			do j=pos_2,onbn-1
				obn(j)=obn(j+1)
				!write(99,*) 'j obn(j) ', j,obn(j) 
			end do
		endif
		obn(onbn)=0  ! zero old entry
		onbn=onbn-1
		obn(0)=obn(onbn)
	else if(has_1 .and. .not. has_2) then
		! keeping nd1 so do nothing
	else if(has_2 .and. .not. has_1) then
		obn(pos_2)=nd1  ! replace nd2 with nd1 in boundary list
	endif


	! if outer boundary list contained node nn, it is now renumbered to nd2
	do i=0,onbn
		if (obn(i).eq.nn) then 
			obn(i)=nd2         ! update boundary node list
		endif
	end do

	dropped=.true.
	nn=nn-1

	!write(99,*) ' '
	!write(99,*) ' after propose_drop_node nn ',nn
	!write(99,*) ' onbn ',onbn
	!write(99,*) (obn(i),i=0,onbn)
	!do j=1,area
	!	write(99,*) ' area nbn ',j,nbn(j)
	!	write(99,*) (bn(j,i),i=0,nbn(j))
	!end do

end subroutine propose_drop_node
!----------------------------------------------------------------------
subroutine drop_node(ndl,nk)
	use gb
	implicit none

	integer :: i, j, k, n1, node_drop, nk, node_keep

	logical has_drop, has_keep
	integer :: ndl


	do k=1,area
		has_drop=.false.
		has_keep=.false.
		do i=1,nbn(k) ! loop over area segments
			n1=bn(k,i)
			if (n1.eq.ndl) then
				has_drop=.true.
				node_drop=i
			endif
			if (n1.eq.nk) then
				has_keep=.true.
				node_keep=i
			endif
		end do

		if(has_drop) then
			if(has_keep) then
				! Delete drop node from list and reduce nbn(k) by 1
				j=node_drop
				if(j.lt.nbn(k)) then
					do
						bn(k,j)=bn(k,j+1)
						j=j+1
						if(j >= nbn(k)) exit
					end do
				endif
				nbn(k)=nbn(k)-1
				bn(k,0)=bn(k,nbn(k))
			else
				! Substitute keep node for drop node
				bn(k,node_drop)=nk
				if(node_drop.eq.0) bn(k,nbn(k))=nk
				if(node_drop.eq.nbn(k)) bn(k,0)=nk
			endif
		endif
	end do

	do k=1,area
		do i=0,nbn(k)  ! loop over area segments
			if (bn(k,i).eq.nn) then ! copy coords of node nn to drop node
				x(ndl)=x(nn)
				y(ndl)=y(nn)
				bn(k,i)=ndl         ! update boundary node list
			endif
		end do
	end do      


	! Outer boundary
	has_drop=.false.
	has_keep=.false.
	do i=1,onbn ! loop over area segments
		n1=obn(i)
		if (n1.eq.ndl) then
			has_drop=.true.
			node_drop=i
		endif
		if (n1.eq.nk) then
			has_keep=.true.
			node_keep=i
		endif
	end do

	if(has_drop) then
		if(has_keep) then
			! Delete drop node from list and reduce nbn(k) by 1
			j=node_drop
			if(j.lt.onbn) then
				do
					obn(j)=obn(j+1)
					j=j+1
					if(j >= onbn) exit
				end do
			endif
			onbn=onbn-1
			obn(0)=obn(onbn)
		else
			! Substitute keep node for drop node
			obn(node_drop)=nk
			if(node_drop.eq.0) obn(nbn(k))=nk
			if(node_drop.eq.nbn(k)) obn(0)=nk
		endif
	endif

	do i=0,onbn ! loop over area segments
		if (obn(i).eq.nn) then
			x(ndl)=x(nn)
			y(ndl)=y(nn)
			obn(i)=ndl
		endif
	end do

	nn=nn-1

!	write(99,*) ' after drop_node nn ',nn
!	write(99,*) ' onbn ',onbn
!	write(99,*) (obn(i),i=1,onbn)
!	do j=1,area
!		write(99,*) ' area nbn ',j,nbn(j)
!		write(99,*) (bn(j,i),i=1,nbn(j))
!	end do

end subroutine drop_node
!----------------------------------------------------------------------
subroutine shuffle_arrays(jnt)
	use gb
	implicit none

	integer :: i,j
	integer :: jnt(nn)

	real, allocatable :: rdum(:)
	integer, allocatable :: ldum(:), ndummy(:,:), bdummy(:,:)

	allocate(rdum(nn),ldum(nn),ndummy(ne,3),bdummy(0:area,0:nb_cur), stat=ialloc)
	call check_alloc(ialloc,'shuffle_arrays work arrays')


	do i=1,nn
		rdum(jnt(i))=x(i)
	end do

	do i=1,nn
		x(i)=rdum(i)
	end do

	do i=1,nn
		rdum(jnt(i))=y(i)
	end do

	do i=1,nn
		y(i)=rdum(i)
	end do

	do i=1,nn
		ldum(jnt(i))=node(i)
	end do

	do i=1,nn
		node(i)=ldum(i)
	end do

	do i=1,ne
		ndummy(i,1)=jnt(in(i,1))
		ndummy(i,2)=jnt(in(i,2))
		ndummy(i,3)=jnt(in(i,3))
	end do

	do i=1,ne
		in(i,1)=ndummy(i,1)
		in(i,2)=ndummy(i,2)
		in(i,3)=ndummy(i,3)
	end do

	! outer boundary
	j=1
	do i=0,onbn
		bdummy(j,i)=jnt(obn(i))
	end do
	do i=0,onbn
		obn(i)=bdummy(j,i)
	end do

	do j=1,area
		do i=0,nbn(j)
			bdummy(j,i)=jnt(bn(j,i))
		end do
		do i=0,nbn(j)
			bn(j,i)=bdummy(j,i)
		end do
	end do

	deallocate(rdum,ldum,ndummy,bdummy)

end subroutine shuffle_arrays
!----------------------------------------------------------------------
subroutine fix_short_segs_batch
	use gb
	implicit none		

	integer :: i, nd1, nd2, pass, nseg_old
	real(dr) :: seg_l
	logical :: dropped
	character*60 :: pass_msg

	logical,allocatable :: n_dropped(:)   ! node has been dropped

	allocate(n_dropped(nn),stat=ialloc)
	call check_alloc(ialloc,'fix_short_segs_batch work array')  

	pass=0
	nseg_old=0
	outer_loop: do 
		n_dropped(:)=.false.
		call calc_segments
		if(nseg==nseg_old) exit outer_loop

		nseg_old=nseg
		pass=pass+1
		write(pass_msg,'(a,i4,a)') 'Remove short segments, pass ',pass,'...' 
		call gb_message(pass_msg)
!		write(99,*) ' pass ', pass
!		write(99,*) ' nseg ', nseg
!		do i=1,nseg
!			write(99,*) i,seg_node(i,1),seg_node(i,2)

!		end do
		do i=1,nseg
			nd1=seg_node(i,1)
			nd2=seg_node(i,2)
	        if(check(node(nd1),chosen) .and. check(node(nd2),chosen)) then 

				if(.not. n_dropped(nd1) .and. .not. n_dropped(nd2)) then  ! only do anything if neither node changed
					seg_l=sqrt((x(nd1)-x(nd2))**2+(y(nd1)-y(nd2))**2)
					if(seg_l.lt.segl_user) then
						call propose_drop_node(nd1,nd2,dropped)
						if(dropped) then
							n_dropped(nd2)=.true.
							n_dropped(nn+1)=.true.
						endif
					endif
				endif
			endif
			call gb_progress(int(real(i)/real(nseg)*100))
		end do
		call gb_message_close
	end do outer_loop

	deallocate(n_dropped)

end subroutine fix_short_segs_batch
!----------------------------------------------------------------------
subroutine direct(xm,ym,x1,y1,x2,y2,in)
	use machine_constants
	implicit none

	logical :: in
	real(dr) :: xm,ym,x1,y1,x2,y2
	real(dr) :: f1

	in=.false.
	f1=(ym-y1)*(x2-x1)-(xm-x1)*(y2-y1)
	if(f1.gt.0.0) then
		in=.true.
	endif
end subroutine direct
