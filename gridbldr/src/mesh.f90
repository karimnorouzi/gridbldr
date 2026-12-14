!----------------------------------------------------------------------
subroutine mesh_menu 
    use gb 
	implicit none

	integer :: iopt
	character(30) :: option_list(6)
	option_list=(/	'Trim',  & 
					'Fit in .OVR',  & 
					'Area numbers from .GEN',  & 
					'No vertical exaggeration', &
					'Treat as rectangles',  & 
					'Reset grid defaults' &
				/)

    if(plan_view) option_list(4)='Allow vertical exaggeration' 
    if(rect_mesh) option_list(5)='Treat as triangles' 
			 
	iopt=1
	do
		call vmenu(option_list,6,nwx,nwy,'Edit mesh','rect.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call mesh_trim_menu 
		case (2) 
			if(structured_numbering) then
				call fit_quads_within_ovr
				if(abort) cycle
			else
				call warn_wait('Only works for structured rectangular meshes') 
			endif
		case (3) 
			call read_gendat_for_size 
			if(abort) cycle
			call area_num_from_gendat 
		case(4) 
			plan_view= .not. plan_view
		    if(plan_view) then
				option_list(4)='Allow vertical exaggeration' 
				call plot_defaults
				call do_screen_plot 
			else
				option_list(4)='No vertical exaggeration' 
			endif
		case (5) 
			if(paired_elements) then
				rect_mesh=.not.  rect_mesh 
				if(rect_mesh) then
					option_list(5)='Treat as triangles' 
				else
					option_list(5)='Treat as rectangles' 
				endif
			else
				call warn_wait('Only works for paired element meshes') 
			endif
			call do_screen_plot
		case (6)
			call plot_defaults
			call do_screen_plot 
		end select
    end do  
end subroutine mesh_menu                                                            
!----------------------------------------------------------------------
subroutine mesh_trim_menu 
    use gb 
	implicit none

	integer :: iopt
	character(25) :: option_list(2)
	option_list=(/	'Element (chosen)',  & 
					'Node (chosen)'  & 
				/)

	iopt=1
	do
		call vmenu(option_list,2,nwx,nwy,'Trim mesh','trim.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call p_element_menu 
			call trim_by_chosen_element 
			if(abort) cycle
			cur_prefix=cur_prefix(:flen)//'_trimmed'
		case (2) 
			call p_node_menu 
			call trim_by_chosen_node 
			if(abort) cycle
			cur_prefix=cur_prefix(:flen)//'_trimmed'
		end select
    end do  
end subroutine mesh_trim_menu                                                            
!----------------------------------------------------------------------
subroutine area_num_from_gendat
	use gb
	implicit none

	integer :: i, j, npoly 
	real(dr) ::  xc, yc
	real(dr) ::  xc2, yc2
	real(dr), allocatable ::  xpoly(:),ypoly(:) 
	logical :: in_poly

	el_area(:)=-999

	open(8,file=cur_prefix(:flen)//'.gen',status='old',form='formatted')
	read(8,'(a)') title(1)
	read(8,*) nn_in,area_in
	read(8,*) plan_view_file
	read(8,*) xmin,xmax,ymin,ymax
	read(8,*) scr_ratio
	read(8,*) segl_user

	do i=1,nn_in
		read(8,*) x_in(i),y_in(i)
	end do

	read(8,*) onbn_in
	read(8,*) (obn_in(i),i=0,onbn_in)


	read(8,*) nbn_in_max
	do i=1,area_in
		if (plan_view_file) then
			read(8,*) elength_in(i)
		else
			read(8,*) elength_in(i), y_elength_in(i)
		endif
		read(8,*) stretch_factor_in(i)
		read(8,*) ndrop_rate_in(i)
		read(8,*) hole_in(i)
		read(8,*) nbn_in(i)
		read(8,*) (bn_in(i,j),j=0,nbn_in(i))

		! Test if any elements are in this area
		npoly=nbn_in(i)+1
		allocate(xpoly(npoly),ypoly(npoly),stat=status)
		if(status /= 0) then
			write(*,*) 'ALLOCATION ERROR: Arrays xpoly, ypoly'
			stop
		endif


		do j=1,nbn_in(i)
			xpoly(j)=x_in(bn_in(i,j))
			ypoly(j)=y_in(bn_in(i,j))
		end do
		xpoly(npoly)=xpoly(1)
		ypoly(npoly)=ypoly(1)

		if(.not. rect_mesh) then
			do j=1,ne
				call find_centroid(j,xc,yc)
				if(in_poly(npoly,xpoly,ypoly,xc,yc)) then
					el_area(j)=i
				endif
			end do
		else
			do j=1,ne,2
				call find_centroid(j,xc,yc)
				call find_centroid(j+1,xc2,yc2)
				xc=(xc+xc2)/2.0d0
				yc=(yc+yc2)/2.0d0
				if(in_poly(npoly,xpoly,ypoly,xc,yc)) then
					el_area(j)=i
					el_area(j+1)=i
				endif
			end do
		endif

		deallocate(xpoly, ypoly)
	end do

	close(8)

end subroutine area_num_from_gendat

!----------------------------------------------------------------------
subroutine fit_quads_within_ovr
	! this only works with .ovr files containing 4 polylines which should share end points
	! i..e. they should define a 4-sided irregular domain
    use gb 
	implicit none

	integer :: i, j, k, ii, jj, iside, ix, iy
	integer :: n1, n2, n3, n4
	real(dr), allocatable :: side_length(:), rmu_ovr(:)
	real(dr), allocatable :: gside_length(:), rmu_gx(:), rmu_gy(:)
	real(dr) :: x_tmp(nn), y_tmp(nn)
	 
    ! Pick which overlay to use
    call read_overlay 
	plan_view=plan_view_file

    if(nnovr <= 0) return 

	allocate(side_length(nnovr),rmu_ovr(nnovr),stat=status)
	if(status /= 0) then
		write(*,*) 'fit_quads_within_ovr overlay arrays'
		stop
	endif

	allocate(gside_length(max(nx,ny)),rmu_gx(nx),rmu_gy(ny),stat=status)
	if(status /= 0) then
		write(*,*) 'fit_quads_within_ovr grid arrays'
		stop
	endif


	! mesh numbering scheme
	if(number_y_first) then
		n1=1
		n2=(nx-1)*ny+1 
		n3=nn 
		n4=ny 
		!increments
		ix=ny
		iy=1
	else
		! corners
		n1=1 
		n2=nx
		n3=nn 
		n4=(ny-1)*nx+1 
		!increments
		ix=1
		iy=nx
	endif

	! work with temporary arrays
	do i=1,nn
		x_tmp(i)=x(i)
		y_tmp(i)=y(i)
	end do
     
    !---------------------------------------------------------------------------
	! first side

	iside=0
	side_length(:)=0.0d0
	i=2
    do  
        if(abs(xo(i)-xo(1)).gt.1.e-5) then ! valid coordinate 
			iside=iside+1
			if(iside==1) then ! set initial side length
				side_length(iside)=0.0d0 
			else   ! sum to side length
				side_length(iside)=side_length(iside-1)+sqrt((xo(i)-xo(i-1))**2 + (yo(i)-yo(i-1))**2) 
			end if 
			i=i+1
		else
			exit
		endif
	end do

	! compute rmu_ovr for side
	rmu_ovr(:)=0.0
	do j=1,iside
		rmu_ovr(j)=side_length(j)/side_length(iside)
	end do


	! compute rmu_gx 
	jj=0
	do j=n1,n2,ix
		jj=jj+1
		if(jj==1) then ! set initial side length
			gside_length(jj)=0.0d0 
		else   ! sum to gside length
			gside_length(jj)=gside_length(jj-1)+sqrt((x(j)-x(j-ix))**2 + (y(j)-y(j-ix))**2) 
		end if 
	end do

	rmu_gx(:)=0.0
	do j=1,nx
		rmu_gx(j)=gside_length(j)/gside_length(nx)
	end do	 

	! map the boundary nodes along side 1 to the .ovr boundary 1
	x_tmp(n1)=xo(i-iside)
	y_tmp(n1)=yo(i-iside)
	jj=1
	do j=n1+ix,n2,ix
		jj=jj+1
		! find the position of this node based on rmu
		do k=1,iside-1
			ii=i-iside-1+k
			if(rmu_gx(jj) >= rmu_ovr(k) .and. rmu_gx(jj) <= rmu_ovr(k+1)) then  ! found it
				x_tmp(j)=xo(ii)+ (rmu_gx(jj)-rmu_ovr(k))/(rmu_ovr(k+1)-rmu_ovr(k))*(xo(ii+1)-xo(ii))
				y_tmp(j)=yo(ii)+ (rmu_gx(jj)-rmu_ovr(k))/(rmu_ovr(k+1)-rmu_ovr(k))*(yo(ii+1)-yo(ii))
				exit
			endif
		end do 
	end do

    !---------------------------------------------------------------------------
	! second side
	iside=0
	side_length(:)=0.0d0
	i=i+1
    do  
        if(abs(xo(i)-xo(1)).gt.1.e-5) then ! valid coordinate 
			iside=iside+1
			if(iside==1) then ! set initial side length
				side_length(iside)=0.0d0 
			else   ! sum to side length
				side_length(iside)=side_length(iside-1)+sqrt((xo(i)-xo(i-1))**2 + (yo(i)-yo(i-1))**2) 
			endif
			i=i+1
		else
			exit
		endif
	end do

	! compute rmu_ovr for side
	rmu_ovr(:)=0.0
	do j=1,iside
		rmu_ovr(j)=side_length(j)/side_length(iside)
	end do	 


	! compute rmu_gy 
	jj=0
	do j=n2,n3,iy
		jj=jj+1
		if(jj==1) then ! set initial side length
			gside_length(jj)=0.0d0 
		else   ! sum to gside length
			gside_length(jj)=gside_length(jj-1)+sqrt((x(j)-x(j-iy))**2 + (y(j)-y(j-iy))**2) 
		end if 
	end do

	rmu_gy(:)=0.0
	do j=1,ny
		rmu_gy(j)=gside_length(j)/gside_length(ny)
	end do	 

	! map the boundary nodes along side 1 to the .ovr boundary 1
	x_tmp(n2)=xo(i-iside)
	y_tmp(n2)=yo(i-iside)
	jj=1
	do j=n2+iy,n3,iy
		jj=jj+1
		! find the position of this node based on rmu
		do k=1,iside-1
			ii=i-iside-1+k
			if(rmu_gy(jj) >= rmu_ovr(k) .and. rmu_gy(jj) <= rmu_ovr(k+1)) then  ! found it
				x_tmp(j)=xo(ii)+ (rmu_gy(jj)-rmu_ovr(k))/(rmu_ovr(k+1)-rmu_ovr(k))*(xo(ii+1)-xo(ii))
				y_tmp(j)=yo(ii)+ (rmu_gy(jj)-rmu_ovr(k))/(rmu_ovr(k+1)-rmu_ovr(k))*(yo(ii+1)-yo(ii))
				exit
			endif
		end do 
	end do
    !---------------------------------------------------------------------------
	! third side
	iside=0
	side_length(:)=0.0d0
	i=i+1
    do  
        if(abs(xo(i)-xo(1)).gt.1.e-5) then ! valid coordinate 
			iside=iside+1
			if(iside==1) then ! set initial side length
				side_length(iside)=0.0d0 
			else   ! sum to side length
				side_length(iside)=side_length(iside-1)+sqrt((xo(i)-xo(i-1))**2 + (yo(i)-yo(i-1))**2) 
			end if 
			i=i+1
		else
			exit
		endif
	end do

	! compute rmu_ovr for side
	rmu_ovr(:)=0.0
	do j=1,iside
		rmu_ovr(j)=side_length(j)/side_length(iside)
	end do	 


	! use 1-rmu_gx (i.e reversed)

	! map the boundary nodes along side 1 to the .ovr boundary 1
	x_tmp(n3)=xo(i-iside)
	y_tmp(n3)=yo(i-iside)
	jj=nx
	do j=n3-ix,n4,-ix
		jj=jj-1
		! find the position of this node based on rmu
		do k=1,iside-1
			ii=i-iside-1+k
			if((1.0d0-rmu_gx(jj)) >= rmu_ovr(k) .and. (1.0d0-rmu_gx(jj)) <= rmu_ovr(k+1)) then  ! found it
				x_tmp(j)=xo(ii)+ ((1.0d0-rmu_gx(jj))-rmu_ovr(k))/(rmu_ovr(k+1)-rmu_ovr(k))*(xo(ii+1)-xo(ii))
				y_tmp(j)=yo(ii)+ ((1.0d0-rmu_gx(jj))-rmu_ovr(k))/(rmu_ovr(k+1)-rmu_ovr(k))*(yo(ii+1)-yo(ii))
				exit
			endif
		end do 
	end do
    !---------------------------------------------------------------------------
	! fourth side
	iside=0
	side_length(:)=0.0d0
	i=i+1
    do  
        if(abs(xo(i)-xo(1)).gt.1.e-5) then ! valid coordinate 
			iside=iside+1
			if(iside==1) then ! set initial side length
				side_length(iside)=0.0d0 
			else   ! sum to side length
				side_length(iside)=side_length(iside-1)+sqrt((xo(i)-xo(i-1))**2 + (yo(i)-yo(i-1))**2) 
			end if 
			i=i+1
		else
			exit
		endif
	end do

	! compute rmu_ovr for side
	rmu_ovr(:)=0.0
	do j=1,iside
		rmu_ovr(j)=side_length(j)/side_length(iside)
	end do	 


	! use 1-rmu_gy (i.e. reversed)

	! map the boundary nodes along side 1 to the .ovr boundary 1
	x_tmp(n4)=xo(i-iside)
	y_tmp(n4)=yo(i-iside)
	jj=ny
	do j=n4-iy,n1,-iy
		jj=jj-1
		! find the position of this node based on rmu
		do k=1,iside-1
			ii=i-iside-1+k
			if((1.0d0-rmu_gy(jj)) >= rmu_ovr(k) .and. (1.0d0-rmu_gy(jj)) <= rmu_ovr(k+1)) then  ! found it
				x_tmp(j)=xo(ii)+ ((1.0d0-rmu_gy(jj))-rmu_ovr(k))/(rmu_ovr(k+1)-rmu_ovr(k))*(xo(ii+1)-xo(ii))
				y_tmp(j)=yo(ii)+ ((1.0d0-rmu_gy(jj))-rmu_ovr(k))/(rmu_ovr(k+1)-rmu_ovr(k))*(yo(ii+1)-yo(ii))
				exit
			endif
		end do 
	end do

		
	do i=1,nn
		x(i)=x_tmp(i)
		y(i)=y_tmp(i)
	end do

    call set_bnode_types
	
	call adjust_rectangular_grid(rmu_gx,rmu_gy) 

	call plot_defaults 
    call do_screen_plot 
    saved=.false. 

end subroutine fit_quads_within_ovr                                                   
!----------------------------------------------------------------------
subroutine adjust_rectangular_grid(rmu_gx,rmu_gy)
    use gb
    implicit none

    real(dr) :: rmu_gx(nx),rmu_gy(ny)
    integer :: is, ie, iter


    integer :: i, j, k, ix, iy
    integer :: n1, n2, n3, n4
    integer :: imj, ijm, imjm, ipjm, imjp, ij, ipj, ijp, ipjp
    real(8) :: alpha11,alpha22,alpha12,x_x,x_y,y_x,y_y
    real(8) :: oldx,oldy,newx,newy,cxl,cyl
    real(dr) :: tolx, toly
	real(8),allocatable :: delx(:),dely(:)
	real(8) :: AA,BB,CC,x2_xy,y2_xy
	real(8) :: factor=0.4d0


    call IWinOpen(999,1,50,3)

    ! mesh numbering scheme
    if(number_y_first) then   !!! young-Jin assumes numbering along x first
        ! corners
        n1=1
        n2=(ny-1)*nx+1
        n3=nn
        n4=ny
        !increments
        ix=ny
        iy=1
    else
        ! corners
        n1=1
        n2=nx
        n3=nn
        n4=(nx-1)*ny+1
        !increments
        ix=1
        iy=nx
    endif

    ! first pass, compute two sets of coords based on endpoints
    do i=2,nx-1
        is=(i-1)*ix + 1
        ie=(i-1)*ix + (ny-1)*iy + 1
        do j=2,ny-1
            k=(i-1)*ix + (j-1)*iy + 1
            x(k)=(1.0d0-rmu_gy(j))*x(is)+ rmu_gy(j)*x(ie)
            y(k)=(1.0d0-rmu_gy(j))*y(is)+ rmu_gy(j)*y(ie)
        end do
    end do

    call grid_limits

	allocate(delx(nx-1),dely(ny-1))
	do i=1,nx-1
		delx(i)=rmu_gx(i+1)-rmu_gx(i)
	enddo
	do i=1,ny-1
		dely(i)=rmu_gy(i+1)-rmu_gy(i)
	enddo

    tolx=(xmax-xmin)/dble(nx)*1.e-2
    toly=(ymax-ymin)/dble(ny)*1.e-2
    iter=0
    do
        iter=iter+1
        cxl=-1
        cyl=-1
        do i=2,nx-1
            do j=2,ny-1
                imj=(i-2)*ix+(j-1)*iy+1
                ijm=(i-1)*ix+(j-2)*iy+1
                imjm=(i-2)*ix+(j-2)*iy+1
                ipjm=(i)*ix+(j-2)*iy+1
                imjp=(i-2)*ix+(j)*iy+1
                ij=(i-1)*ix+(j-1)*iy+1
                ipj=(i)*ix+(j-1)*iy+1
                ijp=(i-1)*ix+(j)*iy+1
                ipjp=(i)*ix+(j)*iy+1

                !x_x=(x(ijp)-x(ijm))*0.5d0
                !y_x=(y(ijp)-y(ijm))*0.5d0
                !x_y=(x(ipj)-x(imj))*0.5d0
                !y_y=(y(ipj)-y(imj))*0.5d0

				x_x=(delx(i-1)*delx(i-1)*x(ipj)-delx(i)*delx(i)*x(imj)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*x(ij))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				y_x=(delx(i-1)*delx(i-1)*y(ipj)-delx(i)*delx(i)*y(imj)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*y(ij))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				x_y=(dely(j-1)*dely(j-1)*x(ijp)-dely(j)*dely(j)*x(ijm)+(dely(j)*dely(j)-dely(j-1)*dely(j-1))*x(ij))/dely(j-1)/dely(j)/(dely(j-1)+dely(j))
				y_y=(dely(j-1)*dely(j-1)*y(ijp)-dely(j)*dely(j)*y(ijm)+(dely(j)*dely(j)-dely(j-1)*dely(j-1))*y(ij))/dely(j-1)/dely(j)/(dely(j-1)+dely(j))

                alpha11=x_y*x_y+y_y*y_y
                alpha22=x_x*x_x+y_x*y_x
                alpha12=x_x*x_y+y_x*y_y


				AA=(delx(i-1)*delx(i-1)*x(ipjp)-delx(i)*delx(i)*x(imjp)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*x(ijp))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				BB=x_x
				CC=(delx(i-1)*delx(i-1)*x(ipjm)-delx(i)*delx(i)*x(imjm)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*x(ijm))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				x2_xy=(dely(j-1)*dely(j-1)*AA-dely(j)*dely(j)*CC+(dely(j)*dely(j)-dely(j-1)*dely(j-1))*BB)/dely(j-1)/dely(j)/(dely(j-1)+dely(j))

				AA=(delx(i-1)*delx(i-1)*y(ipjp)-delx(i)*delx(i)*y(imjp)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*y(ijp))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				BB=y_x
				CC=(delx(i-1)*delx(i-1)*y(ipjm)-delx(i)*delx(i)*y(imjm)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*y(ijm))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				y2_xy=(dely(j-1)*dely(j-1)*AA-dely(j)*dely(j)*CC+(dely(j)*dely(j)-dely(j-1)*dely(j-1))*BB)/dely(j-1)/dely(j)/(dely(j-1)+dely(j))

                oldx=x(ij)
                oldy=y(ij)

				x(ij)=2.0d0*alpha11*(delx(i-1)*x(ipj)+delx(i)*x(imj))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				x(ij)=x(ij)+2.0d0*alpha22*(dely(j-1)*x(ijp)+dely(j)*x(ijm))/dely(j-1)/dely(j)/(dely(j-1)+dely(j))
				x(ij)=x(ij)-alpha12*x2_xy*2.0
				x(ij)=x(ij)/(2.0d0*alpha11/delx(i-1)/delx(i)+2.0d0*alpha22/dely(j-1)/dely(j))

				y(ij)=2.0d0*alpha11*(delx(i-1)*y(ipj)+delx(i)*y(imj))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				y(ij)=y(ij)+2.0d0*alpha22*(dely(j-1)*y(ijp)+dely(j)*y(ijm))/dely(j-1)/dely(j)/(dely(j-1)+dely(j))
				y(ij)=y(ij)-alpha12*y2_xy*2.0
				y(ij)=y(ij)/(2.0d0*alpha11/delx(i-1)/delx(i)+2.0d0*alpha22/dely(j-1)/dely(j))

                !x(ij)=alpha11*(x(ijp)+x(ijm))+alpha22*(x(ipj)+x(imj)) -0.5d0*alpha12*(x(ipjp)+x(imjm)-x(ipjm)-x(imjp))
                !x(ij)=x(ij)/(2.0d0*alpha11+2.0d0*alpha22)
                !y(ij)=alpha11*(y(ijp)+y(ijm))+alpha22*(y(ipj)+y(imj)) -0.5d0*alpha12*(y(ipjp)+y(imjm)-y(ipjm)-y(imjp))
                !y(ij)=y(ij)/(2.0d0*alpha11+2.0d0*alpha22)


				newx=factor*x(ij)+(1.0d0-factor)*oldx
				newy=factor*y(ij)+(1.0d0-factor)*oldy

				x(ij)=newx
				y(ij)=newy

                newx=x(ij)
                newy=y(ij)
                newx=dabs(newx-oldx)
                newy=dabs(newy-oldy)
                if(newx>cxl) cxl=newx
                if(newy>cyl) cyl=newy
            enddo
        enddo

        call IWinOutStringXY(1,1,'tolx:')
        call IWinOutDoubleXY(11,1,cxl,frmt(nfrmt_gen))
        call IWinOutDoubleXY(31,1,tolx,frmt(nfrmt_gen))
        call IWinOutStringXY(1,2,'toly:')
        call IWinOutDoubleXY(11,2,cyl,frmt(nfrmt_gen))
        call IWinOutDoubleXY(31,2,toly,frmt(nfrmt_gen))
        call IWinOutStringXY(1,3,'iter:')
        call IWinOutIntegerXY(11,3,iter,8)

        if(cxl<tolx .and. cyl<toly) exit


    end do
	deallocate(delx,dely)

    saved=.false.
    call IWinClose(1)

end subroutine adjust_rectangular_grid
!----------------------------------------------------------------------
subroutine recent_adjust_rectangular_grid(rmu_gx,rmu_gy)
    use gb
    implicit none

    real(dr) :: rmu_gx(nx),rmu_gy(ny)
    integer :: is, ie, iter


    integer :: i, j, k, ix, iy
    integer :: n1, n2, n3, n4
    integer :: imj, ijm, imjm, ipjm, imjp, ij, ipj, ijp, ipjp
    real(8) :: alpha11,alpha22,alpha12,x_x,x_y,y_x,y_y
    real(8) :: oldx,oldy,newx,newy,cxl,cyl
    real(dr) :: tolx, toly
	real(8),allocatable :: delx(:),dely(:)
	real(8) :: AA,BB,CC,x2_xy,y2_xy
	real(8) :: factor=0.4d0


    call IWinOpen(999,1,50,3)

    ! mesh numbering scheme
    if(number_y_first) then   !!! young-Jin assumes numbering along x first
        ! corners
        n1=1
        n2=(ny-1)*nx+1
        n3=nn
        n4=ny
        !increments
        ix=ny
        iy=1
    else
        ! corners
        n1=1
        n2=nx
        n3=nn
        n4=(nx-1)*ny+1
        !increments
        ix=1
        iy=nx
    endif

    ! first pass, compute two sets of coords based on endpoints
    do i=2,nx-1
        is=(i-1)*ix + 1
        ie=(i-1)*ix + (ny-1)*iy + 1
        do j=2,ny-1
            k=(i-1)*ix + (j-1)*iy + 1
            x(k)=(1.0d0-rmu_gy(j))*x(is)+ rmu_gy(j)*x(ie)
            y(k)=(1.0d0-rmu_gy(j))*y(is)+ rmu_gy(j)*y(ie)
        end do
    end do

    call grid_limits

	allocate(delx(nx-1),dely(ny-1))
	do i=1,nx-1
		delx(i)=rmu_gx(i+1)-rmu_gx(i)
	enddo
	do i=1,ny-1
		dely(i)=rmu_gy(i+1)-rmu_gy(i)
	enddo

    tolx=(xmax-xmin)*1.e-4
    toly=(ymax-ymin)*1.e-4
    iter=0
    do
        iter=iter+1
        cxl=-1
        cyl=-1
        do i=2,nx-1
            do j=2,ny-1
                imj=(i-2)*ix+(j-1)*iy+1
                ijm=(i-1)*ix+(j-2)*iy+1
                imjm=(i-2)*ix+(j-2)*iy+1
                ipjm=(i)*ix+(j-2)*iy+1
                imjp=(i-2)*ix+(j)*iy+1
                ij=(i-1)*ix+(j-1)*iy+1
                ipj=(i)*ix+(j-1)*iy+1
                ijp=(i-1)*ix+(j)*iy+1
                ipjp=(i)*ix+(j)*iy+1

                !x_x=(x(ijp)-x(ijm))*0.5d0
                !y_x=(y(ijp)-y(ijm))*0.5d0
                !x_y=(x(ipj)-x(imj))*0.5d0
                !y_y=(y(ipj)-y(imj))*0.5d0

				x_x=(delx(i-1)*delx(i-1)*x(ijp)-delx(i)*delx(i)*x(ijm)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*x(ij))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				y_x=(delx(i-1)*delx(i-1)*y(ijp)-delx(i)*delx(i)*y(ijm)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*y(ij))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				x_y=(dely(j-1)*dely(j-1)*x(ipj)-dely(j)*dely(j)*x(imj)+(dely(j)*dely(j)-dely(j-1)*dely(j-1))*x(ij))/dely(j-1)/dely(j)/(dely(j-1)+dely(j))
				y_y=(dely(j-1)*dely(j-1)*y(ipj)-dely(j)*dely(j)*y(imj)+(dely(j)*dely(j)-dely(j-1)*dely(j-1))*y(ij))/dely(j-1)/dely(j)/(dely(j-1)+dely(j))

                alpha11=x_y*x_y+y_y*y_y
                alpha22=x_x*x_x+y_x*y_x
                alpha12=x_x*x_y+y_x*y_y


				AA=(delx(i-1)*delx(i-1)*x(ipjp)-delx(i)*delx(i)*x(ipjm)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*x(ipj))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				BB=x_x
				CC=(delx(i-1)*delx(i-1)*x(imjp)-delx(i)*delx(i)*x(imjm)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*x(imj))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				x2_xy=(dely(j-1)*dely(j-1)*AA-dely(j)*dely(j)*CC+(dely(j)*dely(j)-dely(j-1)*dely(j-1))*BB)/dely(j-1)/dely(j)/(dely(j-1)+dely(j))

				AA=(delx(i-1)*delx(i-1)*y(ipjp)-delx(i)*delx(i)*y(ipjm)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*y(ipj))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				BB=y_x
				CC=(delx(i-1)*delx(i-1)*y(imjp)-delx(i)*delx(i)*y(imjm)+(delx(i)*delx(i)-delx(i-1)*delx(i-1))*y(imj))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				y2_xy=(dely(j-1)*dely(j-1)*AA-dely(j)*dely(j)*CC+(dely(j)*dely(j)-dely(j-1)*dely(j-1))*BB)/dely(j-1)/dely(j)/(dely(j-1)+dely(j))

                oldx=x(ij)
                oldy=y(ij)

				x(ij)=2.0d0*alpha11*(delx(i-1)*x(ijp)+delx(i)*x(ijm))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				x(ij)=x(ij)+2.0d0*alpha22*(dely(j-1)*x(ipj)+dely(j)*x(imj))/dely(j-1)/dely(j)/(dely(j-1)+dely(j))
				x(ij)=x(ij)-alpha12*x2_xy*2.0
				x(ij)=x(ij)/(2.0d0*alpha11/delx(i-1)/delx(i)+2.0d0*alpha22/dely(j-1)/dely(j))

				y(ij)=2.0d0*alpha11*(delx(i-1)*y(ijp)+delx(i)*y(ijm))/delx(i-1)/delx(i)/(delx(i-1)+delx(i))
				y(ij)=y(ij)+2.0d0*alpha22*(dely(j-1)*y(ipj)+dely(j)*y(imj))/dely(j-1)/dely(j)/(dely(j-1)+dely(j))
				y(ij)=y(ij)-alpha12*y2_xy*2.0
				y(ij)=y(ij)/(2.0d0*alpha11/delx(i-1)/delx(i)+2.0d0*alpha22/dely(j-1)/dely(j))

                !x(ij)=alpha11*(x(ijp)+x(ijm))+alpha22*(x(ipj)+x(imj)) -0.5d0*alpha12*(x(ipjp)+x(imjm)-x(ipjm)-x(imjp))
                !x(ij)=x(ij)/(2.0d0*alpha11+2.0d0*alpha22)
                !y(ij)=alpha11*(y(ijp)+y(ijm))+alpha22*(y(ipj)+y(imj)) -0.5d0*alpha12*(y(ipjp)+y(imjm)-y(ipjm)-y(imjp))
                !y(ij)=y(ij)/(2.0d0*alpha11+2.0d0*alpha22)


				newx=factor*x(ij)+(1.0d0-factor)*oldx
				newy=factor*y(ij)+(1.0d0-factor)*oldy

				x(ij)=newx
				y(ij)=newy

                newx=x(ij)
                newy=y(ij)
                newx=dabs(newx-oldx)
                newy=dabs(newy-oldy)
                if(newx>cxl) cxl=newx
                if(newy>cyl) cyl=newy
            enddo
        enddo

        call IWinOutStringXY(1,1,'tolx:')
        call IWinOutDoubleXY(11,1,cxl,frmt(nfrmt_gen))
        call IWinOutDoubleXY(31,1,tolx,frmt(nfrmt_gen))
        call IWinOutStringXY(1,2,'toly:')
        call IWinOutDoubleXY(11,2,cyl,frmt(nfrmt_gen))
        call IWinOutDoubleXY(31,2,toly,frmt(nfrmt_gen))
        call IWinOutStringXY(1,3,'iter:')
        call IWinOutIntegerXY(11,3,iter,8)

        if(cxl<tolx .and. cyl<toly) exit


    end do
	deallocate(delx,dely)

    saved=.false.
    call IWinClose(1)

end subroutine recent_adjust_rectangular_grid
!----------------------------------------------------------------------
subroutine old_adjust_uniform_rectangular_grid(rmu_gy)
    use gb 
	implicit none

	real(dr) :: rmu_gy(ny)    
	integer :: is, ie, iter
 

	integer :: i, j, k, ix, iy
	integer :: n1, n2, n3, n4
	integer :: imj, ijm, imjm, ipjm, imjp, ij, ipj, ijp, ipjp
	real(8) :: alpha11,alpha22,alpha12,x_x,x_y,y_x,y_y
	real(8) :: oldx,oldy,newx,newy,cxl,cyl
	real(dr) :: tolx, toly 

	     
	call IWinOpen(999,1,50,3) 

	! mesh numbering scheme
	if(number_y_first) then
		! corners
		n1=1
		n2=(ny-1)*nx+1 
		n3=nn 
		n4=ny 
		!increments
		ix=ny
		iy=1
	else
		! corners
		n1=1 
		n2=nx
		n3=nn 
		n4=(nx-1)*ny+1 
		!increments
		ix=1
		iy=nx
	endif

	! first pass, compute two sets of coords based on endpoints
	do i=2,nx-1
		is=(i-1)*ix + 1
		ie=(i-1)*ix + (ny-1)*iy + 1
		do j=2,ny-1
			k=(i-1)*ix + (j-1)*iy + 1
			x(k)=(1.0d0-rmu_gy(j))*x(is)+ rmu_gy(j)*x(ie) 	
			y(k)=(1.0d0-rmu_gy(j))*y(is)+ rmu_gy(j)*y(ie)
		end do	 	
	end do

	call grid_limits


    tolx=(xmax-xmin)*1.e-4 
    toly=(ymax-ymin)*1.e-4
	iter=0 
	do
		iter=iter+1
		cxl=-1
		cyl=-1
		do i=2,nx-1
			do j=2,ny-1
				imj=(i-2)*ix+(j-1)*iy+1
				ijm=(i-1)*ix+(j-2)*iy+1
				imjm=(i-2)*ix+(j-2)*iy+1
				ipjm=(i)*ix+(j-2)*iy+1
				imjp=(i-2)*ix+(j)*iy+1
				ij=(i-1)*ix+(j-1)*iy+1
				ipj=(i)*ix+(j-1)*iy+1
				ijp=(i-1)*ix+(j)*iy+1
				ipjp=(i)*ix+(j)*iy+1

				x_x=(x(ijp)-x(ijm))*0.5d0
				y_x=(y(ijp)-y(ijm))*0.5d0
				x_y=(x(ipj)-x(imj))*0.5d0
				y_y=(y(ipj)-y(imj))*0.5d0
				alpha11=x_y*x_y+y_y*y_y
				alpha22=x_x*x_x+y_x*y_x
				alpha12=x_x*x_y+y_x*y_y

				oldx=x(ij)
				oldy=y(ij)

				x(ij)=alpha11*(x(ijp)+x(ijm))+alpha22*(x(ipj)+x(imj)) -0.5d0*alpha12*(x(ipjp)+x(imjm)-x(ipjm)-x(imjp))
				x(ij)=x(ij)/(2.0d0*alpha11+2.0d0*alpha22)
				y(ij)=alpha11*(y(ijp)+y(ijm))+alpha22*(y(ipj)+y(imj)) -0.5d0*alpha12*(y(ipjp)+y(imjm)-y(ipjm)-y(imjp))
				y(ij)=y(ij)/(2.0d0*alpha11+2.0d0*alpha22)

				newx=x(ij)
				newy=y(ij)
				newx=dabs(newx-oldx)
				newy=dabs(newy-oldy)
				if(newx>cxl) cxl=newx
				if(newy>cyl) cyl=newy
			enddo
		enddo

		call IWinOutStringXY(1,1,'tolx:') 
		call IWinOutDoubleXY(11,1,cxl,frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(31,1,tolx,frmt(nfrmt_gen)) 
		call IWinOutStringXY(1,2,'toly:') 
		call IWinOutDoubleXY(11,2,cyl,frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(31,2,toly,frmt(nfrmt_gen)) 
		call IWinOutStringXY(1,3,'iter:') 
		call IWinOutIntegerXY(11,3,iter,8) 

		if(cxl<tolx .and. cyl<toly) exit


	end do

    saved=.false. 
    call IWinClose(1) 

end subroutine old_adjust_uniform_rectangular_grid                                                           
!----------------------------------------------------------------------
subroutine old_adjust_rectangular_grid(rmu_gx,rmu_gy) 
    use gb 
	implicit none
 
	real(dr) :: rmu_gx(nx),rmu_gy(ny)    

	integer :: i, j, k, l, k2, kk, ix, iy, iter
	integer :: n1, n2, n3, n4
	integer :: is, ie
	real(dr) :: maxdiff,diff,tol 
    real(dr) :: xm, ym 
	real(dr) :: x_nx(nn), y_nx(nn)
	real(dr) :: x_ny(nn), y_ny(nn)

	real(dr), allocatable :: length(:), rmu(:)

	logical :: nx_in, ny_in, in_ob

	allocate(length(max(nx,ny)),rmu(max(nx,ny)),stat=status)
	if(status /= 0) then
		write(*,*) 'fit_quads_within_ovr grid arrays'
		stop
	endif
	     
	call IWinOpen(999,1,50,3) 

	! mesh numbering scheme
	if(number_y_first) then
		! corners
		n1=1
		n2=(ny-1)*nx+1 
		n3=nn 
		n4=ny 
		!increments
		ix=ny
		iy=1
	else
		! corners
		n1=1 
		n2=nx
		n3=nn 
		n4=(nx-1)*ny+1 
		!increments
		ix=1
		iy=nx
	endif



	! first pass, compute two sets of coords based on endpoints
	do i=2,nx-1
		is=(i-1)*ix + 1
		ie=(i-1)*ix + (ny-1)*iy + 1
		do j=2,ny-1
			k=(i-1)*ix + (j-1)*iy + 1
			x_nx(k)=(1.0d0-rmu_gy(j))*x(is)+ rmu_gy(j)*x(ie) 	
			y_nx(k)=(1.0d0-rmu_gy(j))*y(is)+ rmu_gy(j)*y(ie)
		end do	 	
	end do
	do j=2,ny-1
		is=(j-1)*iy + 1
		ie=(nx-1)*ix + (j-1)*iy + 1
		do i=2,nx-1
			k=(i-1)*ix + (j-1)*iy + 1
			x_ny(k)=(1.0d0-rmu_gx(i))*x(is)+ rmu_gx(i)*x(ie) 	
			y_ny(k)=(1.0d0-rmu_gx(i))*y(is)+ rmu_gx(i)*y(ie)
		end do	 	
	end do
     
    tol=(xmax-xmin)*1.e-4 
	iter=0
	do
		iter=iter+1
		maxdiff=0.0 
		do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			if (.not. check(node(i),any_bndy) .and.  & 
			.not. check(node(i),well)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				
				nx_in=in_ob(x_nx(i),y_nx(i)) 
				ny_in=in_ob(x_ny(i),y_ny(i)) 
				
				xm=0.0d0 
				ym=0.0d0
				if(nx_in .and. ny_in) then 
					xm=(x_nx(i)+x_ny(i))/2.0 
					ym=(y_nx(i)+y_ny(i))/2.0  
				else if(nx_in .and. .not. ny_in) then
					xm=x_nx(i) 
					ym=y_nx(i)  
				else if(.not. nx_in .and. ny_in) then
					xm=x_ny(i) 
					ym=y_ny(i)  
				else if(.not. nx_in .and. .not. ny_in) then
					xm=x(i) 
					ym=y(i)  
				endif
				diff=sqrt((x(i)-xm)**2  +(y(i)-ym)**2) 
				maxdiff=max(diff,maxdiff) 
				x(i)=xm 
				y(i)=ym 
			endif 
		end do 

		call IWinOutStringXY(1,1,'tol:') 
		call IWinOutDoubleXY(11,1,maxdiff,frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(31,1,tol,frmt(nfrmt_gen)) 
		call IWinOutStringXY(1,3,'iter:') 
		call IWinOutIntegerXY(11,3,iter,8) 

		if (maxdiff < tol .or. iter > 1000) exit 

	!call plot_defaults 
    !call do_screen_plot 
	!call key_pause

		! adjust two sets of coords based on new x's and y's and line lengths
		do i=2,nx
			! compute new length of node string
			length(1)=0.0d0
!			write(99,*) ' nx ',i
			do j=2,ny
				k2=(i-1)*ix + (j-1)*iy + 1
				k=(i-1)*ix + (j-2)*iy + 1
				length(j)=length(j-1)+sqrt((x(k2)-x(k))**2 + (y(k2)-y(k))**2) 
!				write(99,*) ' k , x(k), y(k) ',k , x(k), y(k)
!				write(99,*) ' k2 , x(k2), y(k2) ',k2 , x(k2), y(k2)
!				write(99,*) ' j, length(j) ', j, length(j)
			end do	 	

			! compute rmu of node string
			rmu(:)=0.0d0
			do j=1,ny
				rmu(j)=length(j)/length(ny)
			end do	 

			! compute new coords
			do j=2,ny-1  ! for each interior node on string
				kk=(i-1)*ix + (j-1)*iy + 1
				do l=1,ny-1  ! find where it fits relative to rmu
					k=(i-1)*ix + (l-1)*iy + 1
					k2=(i-1)*ix + l*iy + 1
					if(rmu_gy(j) >= rmu(l) .and. rmu_gy(j) <= rmu(l+1)) then  ! found it
						x_nx(kk)=x(k)+ (rmu_gy(j)-rmu(l))/(rmu(l+1)-rmu(l))*(x(k2)-x(k))
						y_nx(kk)=y(k)+ (rmu_gy(j)-rmu(l))/(rmu(l+1)-rmu(l))*(y(k2)-y(k))
						exit
					endif
				end do
			end do	 	
		end do
		do j=2,ny
			! compute new length of node string
			length(1)=0.0d0
!			write(99,*) ' ny ',j
			do i=2,nx
				k2=(i-1)*ix + (j-1)*iy + 1
				k=(i-2)*ix + (j-1)*iy + 1
				length(i)=length(i-1)+sqrt((x(k2)-x(k))**2 + (y(k2)-y(k))**2) 
!				write(99,*) ' k , x(k), y(k) ',k , x(k), y(k)
!				write(99,*) ' k2 , x(k2), y(k2) ',k2 , x(k2), y(k2)
!				write(99,*) ' i, length(i) ', i, length(i)
			end do	 	

			! compute rmu of node string
			rmu(:)=0.0
			do i=1,nx
				rmu(i)=length(i)/length(nx)
			end do	 

			! compute new coords
			do i=2,nx-1  ! for each interior node on string
				kk=(i-1)*ix + (j-1)*iy + 1
				do l=1,nx-1  ! find where it fits relative to rmu
					k=(l-1)*ix + (j-1)*iy + 1
					k2=l*ix + (j-1)*iy + 1
					if(rmu_gx(i) >= rmu(l) .and. rmu_gx(i) <= rmu(l+1)) then  ! found it
						x_ny(kk)=x(k)+ (rmu_gx(i)-rmu(l))/(rmu(l+1)-rmu(l))*(x(k2)-x(k))
						y_ny(kk)=y(k)+ (rmu_gx(i)-rmu(l))/(rmu(l+1)-rmu(l))*(y(k2)-y(k))
						exit
					endif
				end do
			end do	 	
		end do


	end do

    saved=.false. 
    call IWinClose(1) 

end subroutine old_adjust_rectangular_grid                                                           
!----------------------------------------------------------------------
subroutine trim_by_chosen_element 
    use gb 
	implicit none

	integer :: i, j

	logical, allocatable :: use_n(:)                     ! use node
	logical, allocatable :: use_e(:)                     ! use element
    integer :: nn_u, ne_u
	integer, allocatable :: trunc_index(:)               ! truncated grid has new node numbers

	real(dr), allocatable ::  xnew(:),ynew(:) 
	integer, allocatable :: in_new(:,:)
     

	allocate(use_n(nn),use_e(ne),trunc_index(nn),stat=status)
	if(status /= 0) then
		write(*,*) 'ALLOCATION ERROR: Arrays use_n, use_e, trunc_index'
		stop
	endif
	trunc_index(:) = 0 

	use_e(:)=.false.
	use_n(:)=.false.
	if(.not. rect_mesh) then
		do i=1,ne 
			if(.not. check(elem(i),chosen)) then ! keep element
				use_e(i)=.true.
				do j=1,3
					use_n(in(i,j))=.true.
				end do
			endif 
		end do 
	else
		do i=1,ne,2   
			if(.not. check(elem(i),chosen) .or. .not. check(elem(i+1),chosen) ) then ! keep element
				use_e(i)=.true.
				use_e(i+1)=.true.
				do j=1,3
					use_n(in(i,j))=.true.
					use_n(in(i+1,j))=.true.
				end do
			endif 
		end do
	end if



    ne_u=0   ! count elements used
	do i=1,ne
		if(use_e(i)) ne_u=ne_u+1
	end do
    nn_u=0   ! count nodes used
	do i=1,nn
		if(use_n(i)) then
			nn_u=nn_u+1
			! old node i is now node nn_u
			trunc_index(i)=nn_u
		end if
	end do

	! copy used node and element data to temporary arrays
	allocate(xnew(nn_u),ynew(nn_u),stat=status)
	if(status /= 0) then
		write(*,*) 'ALLOCATION ERROR: Arrays xnew, ynew'
		stop
	endif

    i=0
	do j=1,nn
		if(use_n(j)) then
			i=i+1
			xnew(i)=x(j)
			ynew(i)=y(j)
		endif
	end do

	allocate(in_new(ne_u,3),stat=status)
	if(status /= 0) then
		write(*,*) 'ALLOCATION ERROR: Arrays in_new'
		stop
	endif

	j=0
	do i=1,ne
		if(use_e(i)) then
			j=j+1
			in_new(j,1)=trunc_index(in(i,1))
			in_new(j,2)=trunc_index(in(i,2))
			in_new(j,3)=trunc_index(in(i,3))
		endif
	enddo

	! copy temp to permanent
	nn=nn_u
	ne=ne_u
	do i=1,nn
		x(i)=xnew(i)
		y(i)=ynew(i)
	end do

	do i=1,ne
		do j=1,3
			in(i,j) = in_new(i,j)
		end do
	end do

	call construct_ob 
	call init_chosen 
	call raw_grid
	!call plot_defaults 
    call do_screen_plot 
    saved=.false. 

	structured_numbering=.false.
	if(.not. rect_mesh) paired_elements=.false.

end subroutine trim_by_chosen_element                                                   
!----------------------------------------------------------------------
subroutine trim_by_chosen_node 
    use gb 
	implicit none

	integer :: i, j

	logical, allocatable :: use_n(:)                     ! use node
	logical, allocatable :: use_e(:)                     ! use element
    integer :: nn_u, ne_u
	integer, allocatable :: trunc_index(:)               ! truncated grid has new node numbers

	real(dr), allocatable ::  xnew(:),ynew(:) 
	integer, allocatable :: in_new(:,:)
     

	allocate(use_n(nn),use_e(ne),trunc_index(nn),stat=status)
	if(status /= 0) then
		write(*,*) 'ALLOCATION ERROR: Arrays use_n, use_e, trunc_index'
		stop
	endif
	trunc_index(:) = 0 

	use_e(:)=.false.
	use_n(:)=.false.
	if(.not. rect_mesh) then
		eloop1: do i=1,ne
			do j=1,3
				if(check(node(in(i,j)),chosen)) cycle eloop1 ! don't keep element
			enddo
			use_e(i)=.true.
			do j=1,3
				use_n(in(i,j))=.true.
			end do
		end do eloop1
	else
		eloop2: do i=1,ne,2   
			do j=1,3
				if(check(node(in(i,j)),chosen)) cycle eloop2 ! don't keep element
				if(check(node(in(i+1,j)),chosen)) cycle eloop2 ! don't keep element
			enddo
			use_e(i)=.true.
			use_e(i+1)=.true.
			do j=1,3
				use_n(in(i,j))=.true.
				use_n(in(i+1,j))=.true.
			end do
		end do eloop2
	end if



    ne_u=0   ! count elements used
	do i=1,ne
		if(use_e(i)) ne_u=ne_u+1
	end do
    nn_u=0   ! count nodes used
	do i=1,nn
		if(use_n(i)) then
			nn_u=nn_u+1
			! old node i is now node nn_u
			trunc_index(i)=nn_u
		end if
	end do

	! copy used node and element data to temporary arrays
	allocate(xnew(nn_u),ynew(nn_u),stat=status)
	if(status /= 0) then
		write(*,*) 'ALLOCATION ERROR: Arrays xnew, ynew'
		stop
	endif

    i=0
	do j=1,nn
		if(use_n(j)) then
			i=i+1
			xnew(i)=x(j)
			ynew(i)=y(j)
		endif
	end do

	allocate(in_new(ne_u,3),stat=status)
	if(status /= 0) then
		write(*,*) 'ALLOCATION ERROR: Arrays in_new'
		stop
	endif

	j=0
	do i=1,ne
		if(use_e(i)) then
			j=j+1
			in_new(j,1)=trunc_index(in(i,1))
			in_new(j,2)=trunc_index(in(i,2))
			in_new(j,3)=trunc_index(in(i,3))
		endif
	enddo

	! copy temp to permanent
	nn=nn_u
	ne=ne_u
	do i=1,nn
		x(i)=xnew(i)
		y(i)=ynew(i)
	end do

	do i=1,ne
		do j=1,3
			in(i,j) = in_new(i,j)
		end do
	end do

	call construct_ob 
	call init_chosen 
	call raw_grid 
	call plot_defaults 
    call do_screen_plot 
    saved=.false. 

end subroutine trim_by_chosen_node                                                  
