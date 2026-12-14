 
!----------------------------------------------------------------------
subroutine convert_rch_ascii 
    use gb 
	implicit none 

	integer :: k, itrunc, len
	integer :: nfil
    character(80) :: file_list(maxfil) 
		     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.reach.'//'*',file_list,nfil) 
     
    if(nfil.le.0) return 
     
    itrunc=index(file_list(1),'.reach.') 
     
    do k=1,nfil 
        len=len_trim(file_list(k)) 
        cur_rch_name=file_list(k)(itrunc+7:) 
        ofile=cur_prefix(:flen)//'.ascii_reach.'//cur_rch_name 
        call IOsCopyFile(file_list(k)(:len),ofile) 
    end do 

end subroutine convert_rch_ascii                                                    
!----------------------------------------------------------------------
subroutine read_reach 
    use gb 
	implicit none 

	integer :: i, itrunc
	integer :: nfil, ifil
    character(80) :: file_list(maxfil) 

	real :: rdum, rdum2
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.reach.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No reach files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'Reach prefix_list array') 
    itrunc=index(file_list(1),'.reach.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+7:) 
    end do 
     
    ! present a menu with the hydrograph prefixes
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Reach files ','reach.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
		!     deallocate existing reach arrays
		if(allocated(rchlist)) then 
			deallocate(rchlist,rch_length) 
		endif 
		allocate(rchlist(5000),rch_length(5000),stat=ialloc) 
		call check_alloc(ialloc,'Reach arrays') 
     
		cur_rch_name=file_list(ifil)(itrunc+7:) 
		open(8,file=file_list(ifil),form='formatted') 
		read(8,'(a)') cur_rch_name 
		nnrch=0 
		do 
			read(8,*,iostat=status) rdum,rdum2 
			if(status /= 0) exit 
         
			nnrch=nnrch+1 
			rchlist(nnrch)=rdum 
			rch_length(nnrch)=rdum2 
		end do 
		close(8) 
	end select
     
end subroutine read_reach                                                           
!----------------------------------------------------------------------
subroutine save_reach 
    use gb 
	implicit none 
     
	integer :: i, len

    abort=.false. 
    
	do
		call get_pname('Reach file prefix ',cur_rch_name) 
		if(abort) return 
     
		len=len_trim(cur_rch_name) 
		ofile=cur_prefix(:flen)//'.reach.'//cur_rch_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	end do
     
    CALL message(' Saving '//ofile) 
    open(9,file=ofile,status='unknown',form='formatted') 
    write(9,'(a)') cur_rch_name 
    do i=1,nnrch 
        write(9,*) rchlist(i),rch_length(i) 
    end do 
     
    close(9) 
    call IWinClose(1) 

end subroutine save_reach                                                           
!----------------------------------------------------------------------
subroutine rivers_menu 
    use gb 
	implicit none 

	integer :: iopt
	character(35) :: option_list(6)
	option_list=(/	'Make reach from chosen segments',  & 
					'Map hec2 data to reach',  & 
					'Hec2 elevations',  & 
					'Get reach',  & 
					'Save reach',  & 
					'Calc el grad vec' &
				/) 
     
    do_rch=.true. 
    call plot_reach 
     
	iopt=1
	do
		call vmenu(option_list,6,nwx,nwy,'Rivers','rivers.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call cseg_2_reach 
			call do_screen_plot 
		case (2)   
			if(nnrch > 0) then 
				call hec2_to_reach 
				call do_screen_plot 
			endif 
		case (3)   
			if(nxsec > 0) then   
				call hec2_elevations 
			endif 
		case (4)   
			call read_reach 
			call do_screen_plot 
		case (5)   
			call save_reach 
		case (6)   
			call calc_gradient_vector 
		endselect
	enddo
    
end subroutine rivers_menu 
!----------------------------------------------------------------------
subroutine cseg_2_reach 
    use gb 
	implicit none 

	integer :: i, ncount, nends, node1, n_cur, n_end, i1, i2
	real(dr) :: d1, d2

    integer, allocatable :: ends(:) 
    logical, allocatable :: seg_used(:) 
    integer :: end_nd(100) 
     
    allocate(ends(nn),seg_used(nseg),stat=ialloc) 
    call check_alloc(ialloc,'Cseg_2_reach work arrays') 
     
      ends=0
 
	ncount=1 
	do i=1,nseg 
		if(check(seg_is(i),chosen)) then 
			ends(seg_node(i,1))=ends(seg_node(i,1))+1 
			ends(seg_node(i,2))=ends(seg_node(i,2))+1 
			ncount=ncount+1 
		endif 
	end do 
	nends=0 
	do i=1,nn 
		if(ends(i) == 1) then 
			nends=nends+1 
			if(nends <= 2) end_nd(nends)=i 
			call draw_node(i,yellow,sn_sz*2) 
		end if 
	end do 
 
 
	if(nends == 0) then 
		call warn_wait('No segments chosen') 
		return 
	else if(nends > 2) then 
		call warn_wait('More than 2 endpoints') 
		return 
	else 
		if(allocated(rchlist)) then 
			deallocate(rchlist,rch_length) 
		endif 
		allocate(rchlist(ncount),  & 
		rch_length(ncount),  & 
		stat=ialloc) 
		call check_alloc(ialloc,'Reach array') 
     
		call warn_wait('Click mouse near start of reach') 
		call pick_node(node1) 
		if(abort) return 
		d1=sqrt((x(node1)-x(end_nd(1)))**2+(y(node1)-y(end_nd(1)))**2) 
		d2=sqrt((x(node1)-x(end_nd(2)))**2+(y(node1)-y(end_nd(2)))**2) 
		if(d1 < d2) then 
			n_cur=end_nd(1) 
			n_end=end_nd(2) 
		else 
			n_cur=end_nd(2) 
			n_end=end_nd(1) 
		endif 
     
		nnrch=0 
		seg_used=.false. 
		make_reach: do 
			find_next_seg: do i=1,nseg 
				if(check(seg_is(i),chosen)) then 
					i1=seg_node(i,1) 
					i2=seg_node(i,2) 
					if(i1 == n_cur .and. .not. seg_used(i)) then 
						seg_used(i)=.true. 
						nnrch=nnrch+1 
						if(nnrch == 1) then 
							rchlist(nnrch)=n_cur 
							rch_length(nnrch)=0.0 
							nnrch=nnrch+1 
						end if 
						rchlist(nnrch)=i2 
						n_cur=i2 
						d1=sqrt((x(i1)-x(i2))**2+(y(i1)-y(i2))**2) 
						rch_length(nnrch)=rch_length(nnrch-1)+d1 
						if(n_cur == n_end) exit make_reach 
						cycle make_reach 
					end if 
					if(i2 == n_cur .and. .not. seg_used(i)) then 
						seg_used(i)=.true. 
						nnrch=nnrch+1 
						if(nnrch == 1) then 
							rchlist(nnrch)=n_cur 
							rch_length(nnrch)=0.0 
							nnrch=nnrch+1 
						end if 
						rchlist(nnrch)=i1 
						n_cur=i1 
						d1=sqrt((x(i1)-x(i2))**2+(y(i1)-y(i2))**2) 
						rch_length(nnrch)=rch_length(nnrch-1)+d1 
						if(n_cur == n_end) exit make_reach 
						cycle make_reach 
					end if 
				end if 
			end do find_next_seg 
		end do make_reach 
     
	endif 
 
	deallocate(ends,seg_used) 
end subroutine cseg_2_reach 
!----------------------------------------------------------------------
subroutine hec2_to_reach 
	use gb 
	implicit none 

	integer :: i,j, nr1, nr2
	real(dr) :: h_pi, dx, dy, dl
	real :: wsum_xlch, rmu, ch_mp, dl_ratio, ch_end, dr_ratio

	! read a hec2 formatted file and extract cross-section info
 
	call read_hec2_data 
	if(abort) return 
 
	call IWinOpen(999,1,50,7) 
	call IWinOutStringXY(2,1,'Hec2 total reach length : ') 
	call IWinOutStringXY(2,2,'Grid total reach length : ') 
	call IWinOutStringXY(2,3,'Adjustment factor       : ') 
	call IWinOutStringXY(2,4,'# of Hec2 sections      : ') 
	call IWinOutRealXY(29,1,sum_xlch,frmt(nfrmt_np)) 
	call IWinOutRealXY(29,2,rch_length(nnrch),frmt(nfrmt_np)) 
	rch_fac=rch_length(nnrch)/sum_xlch 
	call IWinOutRealXY(29,3,rch_fac,frmt(nfrmt_np)) 
	call IWinOutIntegerXY(29,4,nxsec,5) 
	call IWinOutCentre(6,'Press any key to continue') 
	call key_pause 
	call IWinClose(1) 
 
	h_pi=pi/2. 
 
	if(yesno('Show elevations?',1)) then 
		do_cs_elev=.true. 
	else 
		do_cs_elev=.false. 
	endif 
 
 
	wsum_xlch=0.0 
	do i=1,nxsec 
		wsum_xlch=wsum_xlch+xlch(i)*rch_fac 
		do j=1,nnrch-1 
			nr1=rchlist(j) 
			nr2=rchlist(j+1) 
			if(wsum_xlch >= rch_length(j) .and.  & 
			wsum_xlch <  rch_length(j+1)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				rmu=(wsum_xlch-rch_length(j)) /  & 
				(rch_length(j+1)-rch_length(j)) 
				xsg(i,2)=(1.0-rmu)*x(nr1)+rmu*x(nr2) 
				ysg(i,2)=(1.0-rmu)*y(nr1)+rmu*y(nr2) 
				dx=x(nr2)-x(nr1) 
				dy=y(nr2)-y(nr1) 
				dl=sqrt(dx**2+dy**2) 
				ch_mp=(stchl(i)+stchr(i))/2.0 
				dl_ratio=(ch_mp-xs(i,1))/dl 
				xsg(i,1)=xsg(i,2)+dy*dl_ratio 
				ysg(i,1)=ysg(i,2)-dx*dl_ratio 
				ch_end=xs(i,rnumst(i))-ch_mp 
				dr_ratio=ch_end/dl 
				xsg(i,3)=xsg(i,2)-dy*dr_ratio 
				ysg(i,3)=ysg(i,2)+dx*dr_ratio 
             
			endif 
		end do 
	end do 
 
end subroutine hec2_to_reach 
!----------------------------------------------------------------------
subroutine plot_hec2_to_reach 
	use gb 
	implicit none 

	integer :: i, k
	real :: rmu_xs, xp, yp

	! plot hec2 data
	call IGrColourN(ncol_vec) 
	call IGrFillPattern(4,0,0) 
	do i=1,nxsec 
		call plabel(secno(i),sngl(xsg(i,2)),sngl(ysg(i,2)),  & 
		2,cx,yellow) 
		call IGrMoveTo(sngl(xsg(i,1)),sngl(ysg(i,1))) 
		call IGrLineTo(sngl(xsg(i,3)),sngl(ysg(i,3))) 
		if(do_cs_elev) then 
			do k=1,rnumst(i) 
				rmu_xs=(xs(i,k)-xs(i,1))/(xs(i,rnumst(i))-xs(i,1)) 
				xp=(1.0-rmu_xs)*xsg(i,1)+rmu_xs*xsg(i,3) 
				yp=(1.0-rmu_xs)*ysg(i,1)+rmu_xs*ysg(i,3) 
				call plabel(sngl(zs(i,k)),xp,yp,2,cx,white) 
			end do 
		endif 
	end do 
 
end subroutine plot_hec2_to_reach 
!----------------------------------------------------------------------
subroutine hec2_elevations 
	use gb 
	implicit none 

	integer :: i, j, k, nr, n_rch, nu, nde
	real :: small, dist_min, dist, wsum_xlch, wsum_xlch_next, rmu, f
	real :: pt_on_line, dl_mp, dl_mp_next, dl_mp_nr, dpointl, elevu, dpointr, elevd
	real :: dr_mp, dr_end, dr_mp_next, dr_end_next, dr_end_nr

	! plot hec2 data
	small=1.e-3 
 
	do i=1,nn 
		!  	  call igrareaclear
		!	  call draw_node(i,white,sn_sz)
		dist_min=1.e20 
		do j=1,nnrch ! find nearest reach node n_rch
			nr=rchlist(j) 
			dist=sqrt((x(i)-x(nr))**2 + (y(i)-y(nr))**2) 
			if(dist < dist_min) then 
				dist_min=dist 
				n_rch=j 
			endif 
		end do 
     
		nr=rchlist(n_rch) ! reach node number
		if(n_rch > 1) nu= rchlist(n_rch-1) ! upstream node (reach numbered from outlet to source)
		if(n_rch < nnrch) nde= rchlist(n_rch+1) ! downstream node
     
		!	  call draw_node(nr,cyan,sn_sz)
		! is the node close enough to reach?
		wsum_xlch=0.0 
		do k=1,nxsec-1 
			wsum_xlch=wsum_xlch+xlch(k)*rch_fac 
			wsum_xlch_next=wsum_xlch+xlch(k+1)*rch_fac 
			if(rch_length(n_rch) >= wsum_xlch-small .and.  & 
			rch_length(n_rch) <= wsum_xlch_next+small) then ! found cross-sections                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          
				rmu=(rch_length(n_rch)-wsum_xlch) /  & 
				(wsum_xlch_next-wsum_xlch) 
				if(n_rch < nnrch) then 
					f=pt_on_line(x(i),y(i),x(nr),y(nr),x(nde),y(nde)) 
				else 
					f=pt_on_line(x(i),y(i),x(nu),y(nu),x(nr),y(nr)) 
				endif 
				if(f <= 0.0) then ! left bank
					dl_mp=(stchl(k)+stchr(k))/2.0-xs(k,1) 
					dl_mp_next=(stchl(k+1)+stchr(k+1))/2.0-xs(k+1,1) 
					dl_mp_nr=dl_mp*(1.0-rmu)+dl_mp_next*rmu 
					if(dist_min < dl_mp_nr) then ! interpolate from left-bank cross-section
						dpointl=xs(k,1)+(1.0-dist_min/dl_mp_nr)*dl_mp 
						call xs_elev(elevu,k,dpointl) 
						dpointr=xs(k+1,1)+(1.0-dist_min/dl_mp_nr)*dl_mp_next 
						call xs_elev(elevd,k+1,dpointr) 
						nprop(i)=(1.0-rmu)*elevu+rmu*elevd 
						call draw_node(i,yellow,sn_sz) 
						call plabel(nprop(i),sngl(x(i)),sngl(y(i)),  & 
						2,sn_sz,pale_grey) 
					endif 
				else ! right bank
					dr_mp=(stchl(k)+stchr(k))/2.0 
					dr_end=xs(k,rnumst(k))-dr_mp 
					dr_mp_next=(stchl(k+1)+stchr(k+1))/2.0 
					dr_end_next=xs(k+1,rnumst(k+1))-dr_mp_next 
					dr_end_nr=dr_end*(1.0-rmu)+dr_end_next*rmu 
					if(dist_min < dr_end_nr) then ! interpolate from right-bank cross-section
						dpointl=dr_mp+dist_min 
						call xs_elev(elevu,k,dpointl) 
						dpointr=dr_mp_next+dist_min 
						call xs_elev(elevd,k+1,dpointr) 
						nprop(i)=(1.0-rmu)*elevu+rmu*elevd 
						call draw_node(i,cyan,sn_sz) 
						call plabel(nprop(i),sngl(x(i)),sngl(y(i)),  & 
						2,sn_sz,pale_grey) 
					endif 
				endif 
			endif 
		end do 
		! if node is on end then check to see if it is oriented perp to reach
		!	  call key_pause
	end do 
 
end subroutine hec2_elevations 
!----------------------------------------------------------------------
subroutine xs_elev(elevl,k,dist_min) 
	use gb 
	implicit none 

	integer :: i, k
	real :: dist_min,  elevl
 
	find_xs_point: do i=1,rnumst(k)-1 
		if(dist_min >= xs(k,i) .and. dist_min <= xs(k,i+1)) then 
			elevl=zs(k,i)+(zs(k,i+1)-zs(k,i)) *  & 
			(dist_min-xs(k,i))/(xs(k,i+1)-xs(k,i)) 
			exit find_xs_point 
		endif 
	end do find_xs_point 
 
end subroutine xs_elev 
!----------------------------------------------------------------------
real function pt_on_line(xpt,ypt,x1,y1,x2,y2) 
	use machine_constants
	implicit none 

	real(dr) :: xpt,ypt,x1,y1,x2,y2 

	pt_on_line=(ypt-y1)*(x2-x1)-(xpt-x1)*(y2-y1) 

end function pt_on_line 
!----------------------------------------------------------------------
subroutine read_hec2_data 
	use gb 
	implicit none 

	integer :: i, nsh, neh, max_numst 
	integer :: nfil, ifil
    character(80) :: file_list(maxfil) 
	integer :: numst 
	real :: rdum, rdum1, rdum2
	character(256) :: line 
	character(2) :: code 
 
 
	abort=.false. 
 
	nfil=maxfil 
	call IOsDirName(curdir) 
	call iosdirentrytype('fd') 
	call iosdirlist(curdir,'*.HEC2',file_list,nfil) !fred .hec2 assumed hec2 data extension

	if(nfil.le.0) then
		call range_error('File error','No HEC2 files exist',' ')
		abort=.true.
		return
	endif

    !       present a menu with the hec2 file names
	call scrl_menu(file_list,nfil,nwx,nwy,'Hec2 files ','hec2.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
     
		cur_hec2_file=file_list(ifil) 
     
		open(8,file=cur_hec2_file,form='formatted') 
     
		get_size_loop: do 
         
			read(8,'(a)',iostat=status) line 
			if(status /= 0) exit get_size_loop 
         
			if(line(1:2) == 'X1') then ! start cross-section definition
				read(line,11) code,rdum2,rdum 
				11                format(a2,10f8.0) 
				numst=nint(rdum) 
				if(numst == 0) then 
					cycle get_size_loop ! a repeat section
				else 
					nxsec=nxsec+1 
					max_numst=max(numst,max_numst) 
					if(status /= 0) then 
						call warn_wait(  & 
						'Problem reading hec2 data') 
						return 
					endif 
				end if 
			end if 
		end do get_size_loop 
		rewind(8) 
     
		if(allocated(xs)) deallocate(xs,zs,rnumst,secno,stchl,stchr,  & 
		xlobl,xlobr,xlch,xsg,ysg) 
		allocate(xs(nxsec,max_numst),  & 
		zs(nxsec,max_numst),  & 
		rnumst(nxsec),  & 
		secno(nxsec),  & 
		stchl(nxsec),  & 
		stchr(nxsec),  & 
		xlobl(nxsec),  & 
		xlobr(nxsec),  & 
		xlch(nxsec),  & 
		xsg(nxsec,3),  & 
		ysg(nxsec,3),  & 
		stat=ialloc) 
		call check_alloc(ialloc,'Hec2 arrays') 
     
		nxsec=0 
		sum_xlch=0.0 
     
		read_loop: do 
			read(8,'(a)',iostat=status) line 
			if(status /= 0) exit read_loop 
         
         
			if(line(1:2) == 'X1') then ! start cross-section definition
				read(line,11) code,rdum1,rdum 
				numst=nint(rdum) 
				if(numst == 0) then 
					cycle read_loop ! a repeat section
				else 
					nxsec=nxsec+1 
					read(line,11) code,secno(nxsec),rnumst(nxsec),  & 
					stchl(nxsec),  & 
					stchr(nxsec),xlobl(nxsec),xlobr(nxsec),xlch(nxsec) 
					sum_xlch=sum_xlch+xlch(nxsec) 
					nsh=1 
					neh=min(5,numst) 
					read_gr: do 
						read(8,'(a)') line 
						if(line(1:2) == 'GR') then ! add to cs data
							read(line(3:),*) (zs(nxsec,i),xs(nxsec,i),  & 
							i=nsh,neh) 
							if(neh == numst) then 
								exit read_gr 
							else 
								nsh=neh+1 
								neh=min(nsh+4,numst) 
							end if 
						end if 
					end do read_gr 
				end if 
			end if 
		end do read_loop 
		close(8) 

	end select 
 
end subroutine read_hec2_data 
!----------------------------------------------------------------------
subroutine plot_reach 
	use gb 
	implicit none 

	integer :: j
 
	call IGrCharJustify('L') 
	call IGrCharRotate(0.0) 
	if(nnrch > 0) then 
		do j=2,nnrch 
			call draw_node(rchlist(j),cyan,sn_sz) 
		enddo 
		call draw_node(rchlist(1),yellow,sn_sz*1.5) 
	endif 
 
end subroutine plot_reach                                                           
!----------------------------------------------------------------------
subroutine order_nodes(nel,n1,n2) 
	! Order nodes n1 and n2 according to local element numbers
	use gb 
	implicit none 

	integer :: i, nel, n1, n2, in1, in2
	integer(di) :: ntemp 
 
	do i=1,3 
		if(in(nel,i) == n1) in1=i 
		if(in(nel,i) == n2) in2=i 
	end do 
 
	! Reverse n1 and n2?
	if(in1 == 2 .and. in2 == 1   .or.  in1 == 3 .and. in2 == 2   .or.  in1 == 1 .and. in2 == 3) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
		ntemp=n1 
		n1=n2 
		n2=ntemp 
	endif 
 
end subroutine order_nodes 
!-----------------------------------------------------------------
subroutine calc_gradient_vector 
	!     Calculate gradient vector from nprop, where nprop is elevation
	use gb 
	implicit none 

	integer :: i, j, l
	real(dr) :: xii(3),yii(3),bb(3),C(3), dl 
	real :: vxsum, vysum
 
	do l=1,ne 
		do i=1,3 
			j=in(l,i) 
			xii(i)=x(j) 
			yii(i)=y(j) 
		end do 
		bb(1)=yii(2)-yii(3) 
		bb(2)=yii(3)-yii(1) 
		bb(3)=yii(1)-yii(2) 
		c(1)=xii(3)-xii(2) 
		c(2)=xii(1)-xii(3) 
		c(3)=xii(2)-xii(1) 
		dl=bb(1)*xii(1)+bb(2)*xii(2)+bb(3)*xii(3) 
		vxsum=0. 
		vysum=0. 
		do i=1,3 
			j=in(l,i) 
			vxsum=vxsum-bb(i)*nprop(j) 
			vysum=vysum-c(i)*nprop(j) 
		end do 
		vxsum=vxsum/dl 
		vysum=vysum/dl 
		evx(l)=vxsum 
		evy(l)=vysum 
	end do 
	call set_vec_params(evx,evy,ne,nvx_e,nvy_e,vsc_e,asc_e) 
 
end subroutine calc_gradient_vector                                                 
