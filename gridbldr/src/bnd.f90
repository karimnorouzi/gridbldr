!----------------------------------------------------------------------
subroutine boundary_menu 
    use gb 
	implicit none


    logical same 
    character(50) :: otitle,dtitle 

	integer :: iopt
	character(17) :: option_list(10)
	option_list=(/	'1st-type',  & 
					'2nd-type',  & 
					'3rd-type',  & 
					'Clear',  & 
					'Info',  & 
					'Get conditions',  & 
					'Save conditions',  & 
					'Plot parameters',  & 
					'Export conditions',  & 
					'Xtras' &
				 /)

    same=.true. 
    do_bplot=.true. 
    do_bnl=.false. 
    call temp_title(2,'Boundary conditions',otitle) 
    call IGrAreaClear 
    call do_screen_plot 



	iopt=1
	do
		call vmenu(option_list,10,nwx,nwy,'Boundary conditions','boundary.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call set_first 
			same=.false. 
		case (2)
			call set_second 
			same=.false. 
    	case (3) 
			call set_third 
			same=.false. 
		case (4)  
			call clear_chosen_bc 
			same=.false. 
		case(5) 
			call show_node_bc 
		case (6)  
			call check_save_bnd(same) 
			call read_bnd 
			if(abort) cycle
			same=.true. 
		case(7)  
			call save_bnd 
			same=.true. 
		case(8) 
			call c_bnd_form 
			same=.false. 
		case (9)  
			call export_bnd 
		case(10) 
			call bnd_xtras_menu 
		end select 
		ioldop=iopt 
		call IGrAreaClear 
		call do_screen_plot 
	end do

    if(.not. same) call check_save_bnd(same) 
    do_bplot=.false. 
    call temp_title(2,otitle,dtitle) 

end subroutine boundary_menu                                                        
!----------------------------------------------------------------------
subroutine pick_n_bseg(narea,istrt,iend)
    use gb
	implicit none

	integer :: narea, nstrt, nend, istrt, iend
	logical :: found

    abort=.false.
    call pick_abnode(nstrt,'seg_strt.mse')
    if(abort) return
    call draw_node(nstrt,blue,sn_sz)
    call pick_abnode(nend,'seg_end.mse')
    if(abort) then
        if(check(node(nstrt),chosen)) then
            call draw_node(nstrt,yellow,sn_sz)
        else
            call draw_node(nstrt,ncol_nd,sn_sz)
        endif
        return
    endif
    call draw_node(nend,blue,sn_sz)

	call find_ob_nodes(narea,nstrt,nend,istrt,iend, found)

	if(.not. found) call find_ab_nodes(narea,nstrt,nend,istrt,iend, found)

end subroutine pick_n_bseg
!----------------------------------------------------------------------
subroutine find_ob_nodes(narea,nstrt,nend,istrt,iend, found)
    use gb
	implicit none

	integer :: i,j
	integer :: narea, nstrt, nend, istrt, iend, istrt_dum
    logical :: found_start,found_end, found
    
    ! search outer segments for start and end
	found_start=.false.
	found_end=.false.

	do i=1,onbn
		if(obn(i).eq.nstrt) then
			found_start=.true.
			istrt=i
		endif
		if(obn(i).eq.nend) then
			found_end=.true.
			iend=i
		endif
	end do

    abort=.true.
	found=.false.
	if(found_start .and. found_end) then
		if(istrt.lt.iend) then
			do j=istrt,iend
				call draw_node(obn(j),blue,sn_sz)
			enddo
			if(yesno('Correct nodes? ',1)) then
				found=.true.
				abort=.false.
			else
				do j=istrt,iend
					if(check(node(obn(j)),chosen)) then
						call draw_node(obn(j),yellow,sn_sz)
					else
						call draw_node(obn(j),ncol_nd,sn_sz)
					endif
				enddo
				do j=iend,onbn
					call draw_node(obn(j),blue,sn_sz)
				enddo
				do j=1,istrt
					call draw_node(obn(j),blue,sn_sz)
				enddo
				if(yesno('Correct nodes? ',1)) then
					istrt_dum=istrt
					istrt=iend
					iend=istrt_dum
					found=.true.
					abort=.false.
				endif
				do j=iend,onbn
					if(check(node(obn(j)),chosen)) then
						call draw_node(obn(j),yellow,sn_sz)
					else
						call draw_node(obn(j),ncol_nd,sn_sz)
					endif
				enddo
				do j=1,istrt
					if(check(node(obn(j)),chosen)) then
						call draw_node(obn(j),yellow,sn_sz)
					else
						call draw_node(obn(j),ncol_nd,sn_sz)
					endif
				enddo
			endif
		else
			do j=istrt,onbn
				call draw_node(obn(j),blue,sn_sz)
			enddo
			do j=1,iend
				call draw_node(obn(j),blue,sn_sz)
			enddo
			if(yesno('Correct nodes? ',1)) then
				found=.true.
				abort=.false.
			else
				do j=istrt,onbn
					if(check(node(obn(j)),chosen)) then
						call draw_node(obn(j),yellow,sn_sz)
					else
						call draw_node(obn(j),ncol_nd,sn_sz)
					endif
				enddo
				do j=1,iend
					if(check(node(obn(j)),chosen)) then
						call draw_node(obn(j),yellow,sn_sz)
					else
						call draw_node(obn(j),ncol_nd,sn_sz)
					endif
				enddo
				do j=iend,istrt
					call draw_node(obn(j),blue,sn_sz)
				enddo
				if(yesno('Correct nodes? ',1)) then
					istrt_dum=istrt
					istrt=iend
					iend=istrt_dum
					found=.true.
					abort=.false.
				endif
				do j=iend,istrt
					if(check(node(obn(j)),chosen)) then
						call draw_node(obn(j),yellow,sn_sz)
					else
						call draw_node(obn(j),ncol_nd,sn_sz)
					endif
				enddo
			endif
		endif
	endif

	if(found) narea=0

end subroutine find_ob_nodes
!----------------------------------------------------------------------
subroutine find_ab_nodes(narea,nstrt,nend,istrt,iend, found)
    use gb
	implicit none

	integer :: i,j
	integer :: narea,nstrt, nend, istrt, iend, istrt_dum
    logical :: found_start,found_end, found

    ! search boundary segments for start and end
    abort=.true.
    do narea=1,area 
		found_start=.false.
		found_end=.false.
		
		do i=1,nbn(narea)
			if(bn(narea,i).eq.nstrt) then
				found_start=.true.
				istrt=i
			endif
			if(bn(narea,i).eq.nend) then
				found_end=.true.
				iend=i
			endif
		end do

		if(found_start .and. found_end) then
			if(istrt.lt.iend) then
				do j=istrt,iend
					call draw_node(bn(narea,j),blue,sn_sz)
				enddo
				if(yesno('Correct nodes? ',1)) then
					found=.true.
				    abort=.false.
					exit
				else
					do j=istrt,iend
						if(check(node(bn(narea,j)),chosen)) then
							call draw_node(bn(narea,j),yellow,sn_sz)
						else
							call draw_node(bn(narea,j),ncol_nd,sn_sz)
						endif
					enddo
					do j=iend,nbn(narea)
						call draw_node(bn(narea,j),blue,sn_sz)
					enddo
					do j=1,istrt
						call draw_node(bn(narea,j),blue,sn_sz)
					enddo
					if(yesno('Correct nodes? ',1)) then
						istrt_dum=istrt
						istrt=iend
						iend=istrt_dum
						found=.true.
					    abort=.false.
						exit
					endif
					do j=iend,nbn(narea)
						if(check(node(bn(narea,j)),chosen)) then
							call draw_node(bn(narea,j),yellow,sn_sz)
						else
							call draw_node(bn(narea,j),ncol_nd,sn_sz)
						endif
					enddo
					do j=1,istrt
						if(check(node(bn(narea,j)),chosen)) then
							call draw_node(bn(narea,j),yellow,sn_sz)
						else
							call draw_node(bn(narea,j),ncol_nd,sn_sz)
						endif
					enddo
				endif
			else
				do j=istrt,nbn(narea)
					call draw_node(bn(narea,j),blue,sn_sz)
				enddo
				do j=1,iend
					call draw_node(bn(narea,j),blue,sn_sz)
				enddo
				if(yesno('Correct nodes? ',1)) then
					found=.true.
					abort=.false.
					exit
				else
					do j=istrt,nbn(narea)
						if(check(node(bn(narea,j)),chosen)) then
							call draw_node(bn(narea,j),yellow,sn_sz)
						else
							call draw_node(bn(narea,j),ncol_nd,sn_sz)
						endif
					enddo
					do j=1,iend
						if(check(node(bn(narea,j)),chosen)) then
							call draw_node(bn(narea,j),yellow,sn_sz)
						else
							call draw_node(bn(narea,j),ncol_nd,sn_sz)
						endif
					enddo
					do j=iend,istrt
						call draw_node(bn(narea,j),blue,sn_sz)
					enddo
					if(yesno('Correct nodes? ',1)) then
						istrt_dum=istrt
						istrt=iend
						iend=istrt_dum
						found=.true.
					    abort=.false.
						exit
					endif
					do j=iend,istrt
						if(check(node(bn(narea,j)),chosen)) then
							call draw_node(bn(narea,j),yellow,sn_sz)
						else
							call draw_node(bn(narea,j),ncol_nd,sn_sz)
						endif
					enddo
				endif
			endif
		endif
    end do

end subroutine find_ab_nodes
!----------------------------------------------------------------------
subroutine convert_bnd_ascii 
    use gb 
	implicit none

	integer :: k, itrunc, len
    integer :: nfil             
    character(80) :: file_list(maxfil) 

     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.bc.'//'*',file_list,nfil) 
     
    if(nfil.le.0) return 
     
    itrunc=index(file_list(1),'.bc.') 
     
    do k=1,nfil 
        len=len_trim(file_list(k)) 
        call read_bnd_file(file_list(k)(:len)) 
         
        cur_bnd_name=file_list(k)(itrunc+4:) 
        ofile=cur_prefix(:flen)//'.ascii_bc.'//cur_bnd_name 
        call save_bnd_file_ascii(ofile) 
    end do 
     
end subroutine convert_bnd_ascii                                                    
!----------------------------------------------------------------------
subroutine save_bnd_file_ascii(filename) 
    use gb 
	implicit none

	integer :: i
    character(*) :: filename 
     
    open(9,file=filename,status='unknown',form='formatted') 
    write(9,'(a)') cur_bnd_name 
    do i=1,nn 
        write(9,*) node(i) 
    end do 
    write(9,'(3g20.8,i12)') (bc_1(i),bc_2(i),bc_3(i),i=1,nn) 
     
    close(9) 
     
end subroutine save_bnd_file_ascii                                                  
!----------------------------------------------------------------------
subroutine bnd_xtras_menu 
    use gb 
	implicit none

	integer :: iopt
	character(13) :: option_list(5)
	option_list=(/	'Head=elev', &
					'Head=func', &
					'Sfunc .SFC', &
					'Ltg3',  & 
					'Flux leaving' &
					/) 
	iopt=1
	do
		call vmenu(option_list,5,nwx,nwy,'Miscellaneous Bc','bxtras.mnu',iopt) 
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call head_eq_elev 
		case (2)  
			call head_eq_func 
		case (3)  
			call save_sfunc 
		case (4)  
			call save_ltg3 
		case (5)  
			call flux_leaving 
		end select 
	end do

end subroutine bnd_xtras_menu                                                       
!----------------------------------------------------------------------
subroutine flux_leaving 
    use gb 
	implicit none
	integer :: i, j, nbc3, n1, n2, nel, len, lenv
	real :: vnorm, sumflux, x1, y1, x2, y2, dist

    integer,allocatable :: nelk(:),n1k(:),n2k(:) 
	real,allocatable ::  vnormk(:) 

	allocate(nelk(nb_cur),n1k(nb_cur),n2k(nb_cur),vnormk(nb_cur),stat=ialloc)
	call check_alloc(ialloc,'flux_leaving work arrays') 

    nbc3=0 
    do j=1,area 
        do  i=1,nbn(j)-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            n1=bn(j,i) 
            n2=bn(j,i+1) 
            if(check(node(n1),b_3rd_type) .and.  & 
            check(node(n2),b_3rd_type)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
                call find_bel(n1,n2,nel) 
                call calc_vnorm_leaving(nel,n1,n2,vnorm) 
                if(vnorm.gt.0.0) then 
                    nbc3=nbc3+1 
                    nelk(nbc3)=nel 
                    n1k(nbc3)=n1 
                    n2k(nbc3)=n2 
                    vnormk(nbc3)=vnorm 
                endif 
            endif 
        end do 
         
        n1=bn(j,nbn(j)) 
        n2=bn(j,1) 
        if(check(node(n1),b_3rd_type) .and.  & 
        check(node(n2),b_3rd_type)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            call find_bel(n1,n2,nel) 
            call calc_vnorm_leaving(nel,n1,n2,vnorm) 
            if(vnorm.gt.0.0) then 
                nbc3=nbc3+1 
                nelk(nbc3)=nel 
                n1k(nbc3)=n1 
                n2k(nbc3)=n2 
                vnormk(nbc3)=vnorm 
            endif 
        endif 
    end do 
     
     
    len=len_trim(cur_bnd_name) 
    lenv=len_trim(cur_evec_name) 
    ofile=cur_prefix(:flen)//'.flux_leaving.'//  & 
    cur_bnd_name(:len)//'.'//cur_evec_name(:lenv) 
     
    call message(' Saving file '//ofile) 
    open(98,file=ofile,form='formatted') 
     
    write(98,*) nbc3 
    write(98,*) 'Element       Node1         Node2          Vnorm  & 
    Length        Flux' 
    if(nbc3.gt.0) then 
        sumflux=0.0 
        do i=1,nbc3 
            x1=x(n1k(i)) 
            y1=y(n1k(i)) 
            x2=x(n2k(i)) 
            y2=y(n2k(i)) 
            dist=sqrt((x1-x2)**2 + (y1-y2)**2) 
            write(98,'(3i9,3g18.5)') nelk(i),n1k(i),n2k(i),vnormk(i),dist,  & 
            vnormk(i)*dist 
            sumflux=sumflux+vnormk(i)*dist 
        end do 
        write(98,*) ' sumflux ',sumflux 
    endif 
    close(98) 
    call IWinClose(1) 

	deallocate(nelk,n1k,n2k,vnormk)

end subroutine flux_leaving                                                         
!----------------------------------------------------------------------
subroutine calc_vnorm_leaving(nel,n1,n2,vnorm) 
    use gb 
	implicit none

	integer :: n1, n2, nel
	real :: vnorm
    logical :: entering 
    real(dr) :: xv,yv,a,b,c 
     
    xv=x(n1)+evx(nel) 
    yv=y(n1)+evy(nel) 
     
    !      open(97,file='vxvy.dat',status='unknown')
    !      read(97,*) vx,vy
     
    !      xv=x(n1)+vx
    !      yv=y(n1)+vy
     
    entering=.false. 
    vnorm=0.0 
     
    call direct(xv,yv,x(n1),y(n1),x(n2),y(n2),entering) 
    if(.not. entering) then 
        if(abs(x(n2)-x(n1)).gt.0.0) then 
            a=(y(n2)-y(n1))/(x(n2)-x(n1)) 
            b=-1.0 
            c=y(n1)-a*x(n1) 
            vnorm=abs((a*xv+b*yv+c)/(sqrt(a**2+b**2))) 
        else 
            vnorm=abs(evx(nel)) 
        endif 
    endif 
     
end subroutine calc_vnorm_leaving                                                   
!----------------------------------------------------------------------
subroutine head_eq_elev 
    use gb 
	implicit none

	integer :: i

    call p_node_menu 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),chosen)) then 
            call set(node(i),b_1st_type) 
            call clear(node(i),b_2nd_type) 
            call clear(node(i),b_3rd_type) 
            bc_1(i)=y(i) 
        endif 
    end do 

end subroutine head_eq_elev                                                         
!----------------------------------------------------------------------
subroutine head_eq_func 
    use gb 
	implicit none

	integer :: i

    call p_node_menu 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),chosen)) then 
            call set(node(i),b_1st_type) 
            call clear(node(i),b_2nd_type) 
            call clear(node(i),b_3rd_type) 
            bc_1(i)=nprop(i) 
        endif 
    end do 

end subroutine head_eq_func                                                         
!----------------------------------------------------------------------
subroutine set_first 
    use gb 
	implicit none

	integer :: ityp, kexit

    call node_pick_how(ityp,kexit) 
    if(kexit.eq.23) then 
        abort=.true. 
        return 
    endif 
    if(ityp.eq.1) then 
        call set_first_seg 
    else if(ityp.eq.2) then 
        call set_first_node 
    else if(ityp.eq.3) then 
        call set_first_patch 
    else if(ityp.eq.4) then 
        call set_first_line 
    endif 

end subroutine set_first                                                            
!----------------------------------------------------------------------
subroutine set_first_node 
    use gb 
	implicit none

	integer :: n

    call pick_node(n) 
    if (abort) return 
    !
    call set(node(n),b_1st_type) 
    call clear(node(n),b_2nd_type) 
    call clear(node(n),b_3rd_type) 
    call get_value('1st-type value? ',bc_1(n),frmt(nfrmt_ft)) 

end subroutine set_first_node                                                       
!----------------------------------------------------------------------
subroutine set_first_seg 
    use gb 
	implicit none

	integer :: i, narea, istrt, iend, nstrt, nend
	integer :: ifil, my_imenutwo
	real :: tleng, dx, dy, val, sval, eval, cleng
	real :: v_lin

	allocate(lbn(0:max(nb_cur,no_cur)),stat=ialloc)
	call check_alloc(ialloc,'set_first_seg lbn')

    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(check(node(i),any_bndy)) then 
            call clear(node(i),chosen) 
        endif 
    end do 

	call pick_n_bseg(narea,istrt,iend)
	if(abort) then
		deallocate(lbn)
		return
	endif

	if(narea == 0) then
		lnbn=onbn
		do i=0,lnbn
			lbn(i)=obn(i)
		end do      
	else
		lnbn=nbn(narea)
		do i=0,lnbn
			lbn(i)=bn(narea,i)
		end do      
	endif

    nstrt=lbn(istrt) 
    nend=lbn(iend) 
    !
    ifil=my_IMenuTwo  & 
    ('Uniform','Variable','Spatially distribute how? ',1,1) 
    !
    !     Compute the boundary length for variable bc's linear interp
    if(ifil.eq.2) then 
        tleng=0.0 
        i=istrt 
        do
			nd=lbn(i) 
			if(i.eq.lnbn) then 
				dsn=lbn(1) 
			else 
				dsn=lbn(i+1) 
			endif 
			dx=x(dsn)-x(nd) 
			dy=y(dsn)-y(nd) 
			tleng=tleng+sqrt(dx**2+dy**2) 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit 
		end do
    endif 
    !
    if(ifil.eq.1) then 
        val=bc_1(nstrt) 
        call get_value('Uniform 1st-type value? ',val,frmt(nfrmt_ft)) 
        i=istrt 
        do
			nd=lbn(i) 
			call set(node(nd),b_1st_type) 
			call clear(node(nd),b_2nd_type) 
			call clear(node(nd),b_3rd_type) 
			bc_1(nd)=val 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit 
		end do
        call set(node(nend),b_1st_type) 
        call clear(node(nend),b_2nd_type) 
        call clear(node(nend),b_3rd_type) 
        bc_1(nend)=val 
    else 
        sval=bc_1(nstrt) 
        eval=bc_1(nend) 
        call get_value('Start 1st-type value? ',sval,  & 
        frmt(nfrmt_ft)) 
        call get_value('End 1st-type value? ',eval,  & 
        frmt(nfrmt_ft)) 
        cleng=0.0 
        i=istrt 
        do
			nd=lbn(i) 
			if(i.eq.lnbn) then 
				dsn=lbn(1) 
			else 
				dsn=lbn(i+1) 
			endif 
			call set(node(nd),b_1st_type) 
			call clear(node(nd),b_2nd_type) 
			call clear(node(nd),b_3rd_type) 
			bc_1(nd)=v_lin(0.0,tleng,sval,eval,cleng) 
			dx=x(dsn)-x(nd) 
			dy=y(dsn)-y(nd) 
			cleng=cleng+sqrt(dx**2+dy**2) 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit 
		end do
        call set(node(nend),b_1st_type) 
        call clear(node(nend),b_2nd_type) 
        call clear(node(nend),b_3rd_type) 
        bc_1(nend)=eval 
    endif 

	deallocate(lbn)

end subroutine set_first_seg                                                        
!----------------------------------------------------------------------
subroutine set_first_patch 
    use gb 
	implicit none

	integer :: i
	real :: val

    call tog_n_clr 
    call p_node_menu 
    !
    val=0.0 
    call get_value('1st-type value? ',val,frmt(nfrmt_ft)) 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(check(node(i),chosen)) then 
            call set(node(i),b_1st_type) 
            call clear(node(i),b_2nd_type) 
            call clear(node(i),b_3rd_type) 
            bc_1(i)=val 
        endif 
    end do 

end subroutine set_first_patch                                                      
!----------------------------------------------------------------------
subroutine set_second 
    use gb 
	implicit none

	integer :: ityp, kexit

    call node_pick_how(ityp,kexit) 
    if(kexit.eq.23) then 
        abort=.true. 
        return 
    endif 
    if(ityp.eq.1) then 
        call set_second_seg 
    else if(ityp.eq.2) then 
        call set_second_node 
    else if(ityp.eq.3) then 
        call set_second_patch 
    else if(ityp.eq.4) then 
        call warn_wait('Not implemented for second type') 
    endif 

end subroutine set_second                                                           
!----------------------------------------------------------------------
subroutine set_second_node 
    use gb 
	implicit none

	integer :: n

    call pick_node(n) 
    if (abort) return 
    !
    call clear(node(n),b_1st_type) 
    call set(node(n),b_2nd_type) 
    call clear(node(n),b_3rd_type) 
    if(plan_view) then 
        call get_value('2nd-type value? ',bc_2(n),frmt(nfrmt_st)) 
    else 
        call get_value('2nd-type value? ',bc_2(n),frmt(nfrmt_st)) 
    endif 

end subroutine set_second_node                                                      
!----------------------------------------------------------------------
subroutine set_second_seg 
    use gb 
	implicit none

	integer :: i, narea, istrt, iend, nstrt, nend, ifil, ityp2 
	integer :: my_IMenuTwo
	real :: tleng, dx, dy, val, sval, eval, cleng, cl
	real :: v_lin
    logical :: as_rain 

	allocate(lbn(0:nb_cur),stat=ialloc)
	call check_alloc(ialloc,'set_second_seg lbn')

    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(check(node(i),any_bndy)) then 
            call clear(node(i),chosen) 
        endif 
    end do 
    call pick_n_bseg(narea,istrt,iend) 
	if(abort) then
		deallocate(lbn)
		return
	endif


	if(narea == 0) then
		lnbn=onbn
		do i=0,lnbn
			lbn(i)=obn(i)
		end do      
	else
		lnbn=nbn(narea)
		do i=0,lnbn
			lbn(i)=bn(narea,i)
		end do      
	endif

    nstrt=lbn(istrt) 
    nend=lbn(iend) 
    !
    ifil=my_IMenuTwo('Uniform','Variable','Fill type? ',1,1) 
    !
    !     Compute the boundary length for variable bc's linear interp
    if(ifil.eq.2) then 
        tleng=0.0 
        i=istrt 
        do 
			nd=lbn(i) 
			if(i.eq.lnbn) then 
				dsn=lbn(1) 
			else 
				dsn=lbn(i+1) 
			endif 
			dx=x(dsn)-x(nd) 
			dy=y(dsn)-y(nd) 
			tleng=tleng+sqrt(dx**2+dy**2) 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit 
		end do
    endif 
    !
    if(ifil.eq.1) then 
        val=bc_2(nstrt) 
        ityp2=my_IMenuTwo('Nodal','Distributed','Assign how? ',1,1) 
        if(ityp2.eq.1) then 
            call get_value('Uniform 2nd-type value? ',val,frmt(nfrmt_st)) 
        else if(ityp2.eq.2) then 
            call get_value('Uniform 2nd-type value? ',val,  & 
            frmt(nfrmt_st)) 
            if(plan_view) then 
                as_rain=.false. 
            else 
                as_rain=yesno('As rainfall (use X only)? ',2) 
            endif 
        endif 
        i=istrt 
        do 
			nd=lbn(i) 
			usn=lbn(i-1) 
			if(i.eq.lnbn) then 
				dsn=lbn(1) 
			else 
				dsn=lbn(i+1) 
			endif 
			call clear(node(nd),b_1st_type) 
			call set(node(nd),b_2nd_type) 
			call clear(node(nd),b_3rd_type) 
			if(ityp2.eq.1) then 
				bc_2(nd)=val 
			else 
				if(i.eq.istrt) then 
					if(as_rain) then 
						if(x(nd).gt.x(dsn)) then 
							cl=.5*sqrt((x(nd)-x(dsn))**2) 
						else 
							cl=0. 
						endif 
					else 
						cl=.5*sqrt((x(nd)-x(dsn))**2 +  & 
						(y(nd)-y(dsn))**2) 
					endif 
					if(.not. yesno('Truncate start? ',2)) then 
						if(as_rain) then 
							if(x(nd).lt.x(usn)) then 
								cl=cl+.5*sqrt((x(nd)-x(usn))**2) 
							endif 
						else 
							cl=cl+.5*sqrt((x(nd)-x(usn))**2 +  & 
							(y(nd)-y(usn))**2) 
						endif 
					endif 
				else 
					if(as_rain) then 
						if(x(nd).gt.x(dsn)) then 
							cl=.5*sqrt((x(nd)-x(dsn))**2) 
						else 
							cl=0. 
						endif 
						if(x(nd).lt.x(usn)) then 
							cl=cl+.5*sqrt((x(nd)-x(usn))**2) 
						endif 
					else 
						cl=.5*sqrt((x(nd)-x(usn))**2 +  & 
						(y(nd)-y(usn))**2) 
						cl=cl+.5*sqrt((x(nd)-x(dsn))**2 +  & 
						(y(nd)-y(dsn))**2) 
					endif 
				endif 
				bc_2(nd)=val*cl 
			endif 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit 
		end do
        nd=lbn(iend) 
        usn=lbn(iend-1) 
        if(iend.eq.lnbn) then 
            dsn=lbn(1) 
        else 
            dsn=lbn(iend+1) 
        endif 
        call clear(node(nend),b_1st_type) 
        call set(node(nend),b_2nd_type) 
        call clear(node(nend),b_3rd_type) 
        if(ityp2.eq.1) then 
            bc_2(nend)=val 
        else 
            if(as_rain) then 
                if(x(nd).lt.x(usn)) then 
                    cl=.5*sqrt((x(nend)-x(usn))**2) 
                else 
                    cl=0. 
                endif 
            else 
                cl=.5*sqrt((x(nend)-x(usn))**2 +  & 
                (y(nend)-y(usn))**2) 
            endif 
            if(.not. yesno('Truncate end? ',2)) then 
                if(as_rain) then 
                    if(x(nd).gt.x(dsn)) then 
                        cl=cl+.5*sqrt((x(nend)-x(dsn))**2) 
                    endif 
                else 
                    cl=cl+.5*sqrt((x(nend)-x(dsn))**2 +  & 
                    (y(nend)-y(dsn))**2) 
                endif 
            endif 
            bc_2(nend)=val*cl 
        endif 
    else 
        ityp2=my_IMenuTwo('Nodal','Distributed','Assign how? ',1,1) 
        sval=bc_2(nstrt) 
        eval=bc_2(nend) 
        if(ityp2.eq.1) then 
            call get_value('Start 2nd-type value? ',sval,  & 
            frmt(nfrmt_st)) 
            call get_value('End 2nd-type value? ',eval,  & 
            frmt(nfrmt_st)) 
        else if(ityp2.eq.2) then 
            call get_value('Start 2nd-type value? ',sval,  & 
            frmt(nfrmt_st)) 
            call get_value('End 2nd-type value? ',eval,  & 
            frmt(nfrmt_st)) 
            if(plan_view) then 
                as_rain=.false. 
            else 
                as_rain=yesno('As rainfall (use X only)? ',2) 
            endif 
        endif 
        !
        cleng=0.0 
        i=istrt 
        do 
			nd=lbn(i) 
			usn=lbn(i-1) 
			if(i.eq.lnbn) then 
				dsn=lbn(1) 
			else 
				dsn=lbn(i+1) 
			endif 
			call clear(node(nd),b_1st_type) 
			call set(node(nd),b_2nd_type) 
			call clear(node(nd),b_3rd_type) 
			if(ityp2.eq.1) then 
				bc_2(nd)=v_lin(0.0,tleng,sval,eval,cleng) 
			else 
				if(i.eq.istrt) then 
					if(as_rain) then 
						if(x(nd).gt.x(dsn)) then 
							cl=.5*sqrt((x(nd)-x(dsn))**2) 
						else 
							cl=0. 
						endif 
					else 
						cl=.5*sqrt((x(nd)-x(dsn))**2 +  & 
						(y(nd)-y(dsn))**2) 
					endif 
					if(.not. yesno('Truncate start? ',2)) then 
						if(as_rain) then 
							if(x(nd).lt.x(usn)) then 
								cl=cl+.5*sqrt((x(nd)-x(usn))**2) 
							endif 
						else 
							cl=cl+.5*sqrt((x(nd)-x(usn))**2 +  & 
							(y(nd)-y(usn))**2) 
						endif 
					endif 
				else 
					if(as_rain) then 
						if(x(nd).lt.x(usn)) then 
							cl=.5*sqrt((x(nd)-x(usn))**2) 
						else 
							cl=0. 
						endif 
						if(x(nd).gt.x(dsn)) then 
							cl=cl+.5*sqrt((x(nd)-x(dsn))**2) 
						endif 
					else 
						cl=.5*sqrt((x(nd)-x(usn))**2 +  & 
						(y(nd)-y(usn))**2) 
						cl=cl+.5*sqrt((x(nd)-x(dsn))**2 +  & 
						(y(nd)-y(dsn))**2) 
					endif 
				endif 
				bc_2(nd)=v_lin(0.0,tleng,sval,eval,cleng)*cl 
			endif 
			dx=x(dsn)-x(nd) 
			dy=y(dsn)-y(nd) 
			cleng=cleng+sqrt(dx**2+dy**2) 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit 
		end do
        usn=lbn(iend-1) 
        if(iend.eq.lnbn) then 
            dsn=lbn(1) 
        else 
            dsn=lbn(iend+1) 
        endif 
        call clear(node(nend),b_1st_type) 
        call set(node(nend),b_2nd_type) 
        call clear(node(nend),b_3rd_type) 
        if(ityp2.eq.1) then 
            bc_2(nend)=eval 
        else 
            if(as_rain) then 
                if(x(nd).lt.x(usn)) then 
                    cl=.5*sqrt((x(nd)-x(usn))**2) 
                endif 
            else 
                cl=.5*sqrt((x(nend)-x(usn))**2 +  & 
                (y(nend)-y(usn))**2) 
            endif 
            if(.not. yesno('Truncate end? ',2)) then 
                if(as_rain) then 
                    if(x(nd).gt.x(dsn)) then 
                        cl=cl+.5*sqrt((x(nend)-x(dsn))**2) 
                    endif 
                else 
                    cl=cl+.5*sqrt((x(nend)-x(dsn))**2 +  & 
                    (y(nend)-y(dsn))**2) 
                endif 
            endif 
            bc_2(nend)=eval*cl 
        endif 
    endif 

	deallocate(lbn)

end subroutine set_second_seg                                                       
!----------------------------------------------------------------------
subroutine set_second_patch 
    use gb 
	implicit none

	integer :: i, j, l, ityp2, i1, i2, i3 
	integer :: my_IMenuTwo
	real :: val, det
    real :: bb(3) 
    !
    call tog_n_clr 
    call p_node_menu 
    !
    ityp2=my_IMenuTwo('Nodal','Distributed','Assign how? ',1,1) 
    if(ityp2.eq.1) then 
        val=1.0 
        call get_value('2nd-type value? ',val,  & 
        frmt(nfrmt_st)) 
        do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
            if(check(node(i),chosen)) then 
                call clear(node(i),b_1st_type) 
                call set(node(i),b_2nd_type) 
                call clear(node(i),b_3rd_type) 
                bc_2(i)=val 
            endif 
        end do 
        !
    else if(ityp2.eq.2) then 
        val=1.0 
        call get_value('2nd-type value? ',val,  & 
        frmt(nfrmt_st)) 
        !
        !       Initialize flags and zero value
        do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
            if(check(node(i),chosen)) then 
                call clear(node(i),b_1st_type) 
                call set(node(i),b_2nd_type) 
                call clear(node(i),b_3rd_type) 
                bc_2(i)=0.0 
            endif 
        end do 
        do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            i1=in(l,1) 
            i2=in(l,2) 
            i3=in(l,3) 
            BB(1) = Y(i2)-Y(i3) 
            BB(2) = Y(i3)-Y(i1) 
            BB(3) = Y(i1)-Y(i2) 
            DET=(BB(1)*X(i1)+BB(2)*X(i2)+BB(3)*X(i3))/2. 
            do  j=1,3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
                i=in(l,j) 
                if(check(node(i),chosen)) then 
                    bc_2(i)=bc_2(i)+val*det/3. 
                endif 
            end do 
        end do 
    endif 

end subroutine set_second_patch                                                     
!----------------------------------------------------------------------
subroutine set_third 
    use gb 
	implicit none

	integer :: ityp, kexit

    !
    call node_pick_how(ityp,kexit) 
    if(kexit.eq.23) then 
        abort=.true. 
        return 
    endif 
    if(ityp.eq.1) then 
        call set_third_seg 
    else if(ityp.eq.2) then 
        call set_third_node 
    else if(ityp.eq.3) then 
        call set_third_patch 
    else if(ityp.eq.4) then 
        call warn_wait('Not implemented for third type') 
    endif 

end subroutine set_third                                                            
!----------------------------------------------------------------------
subroutine set_third_node 
    use gb 
	implicit none

	integer :: n 

    call pick_node(n) 
    if (abort) return 
    !
    call clear(node(n),b_1st_type) 
    call clear(node(n),b_2nd_type) 
    call set(node(n),b_3rd_type) 
    call get_value('3rd-type value? ',bc_3(n),frmt(nfrmt_tt)) 

end subroutine set_third_node                                                       
!----------------------------------------------------------------------
subroutine set_third_seg 
    use gb 
	implicit none

	integer :: i, narea, istrt, iend, nstrt, nend, ifil
	integer :: my_IMenuTwo
	real :: tleng, dx, dy, val, sval, eval, cleng
	real :: v_lin

	allocate(lbn(0:nb_cur),stat=ialloc)
	call check_alloc(ialloc,'set_third_seg lbn')

    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(check(node(i),any_bndy)) then 
            call clear(node(i),chosen) 
        endif 
    end do 
    call pick_n_bseg(narea,istrt,iend) 
	if(abort) then
		deallocate(lbn)
		return
	endif


	if(narea == 0) then
		lnbn=onbn
		do i=0,lnbn
			lbn(i)=obn(i)
		end do      
	else
		lnbn=nbn(narea)
		do i=0,lnbn
			lbn(i)=bn(narea,i)
		end do      
	endif

    nstrt=lbn(istrt) 
    nend=lbn(iend) 
    !
    ifil=my_IMenuTwo  & 
    ('Uniform','Variable','Spatially distribute how? ',1,1) 
    !
    !     Compute the boundary length for variable bc's linear interp
    if(ifil.eq.2) then 
        tleng=0.0 
        i=istrt 
        do 
			nd=lbn(i) 
			if(i.eq.lnbn) then 
				dsn=lbn(1) 
			else 
				dsn=lbn(i+1) 
			endif 
			dx=x(dsn)-x(nd) 
			dy=y(dsn)-y(nd) 
			tleng=tleng+sqrt(dx**2+dy**2) 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit
		end do
    endif 
    !
    if(ifil.eq.1) then 
        val=bc_3(nstrt) 
        call get_value('Uniform 3rd-type value? ',val,frmt(nfrmt_tt)) 
        i=istrt 
        do 
			nd=lbn(i) 
			call clear(node(nd),b_1st_type) 
			call clear(node(nd),b_2nd_type) 
			call set(node(nd),b_3rd_type) 
			bc_3(nd)=val 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit
		end do
        call clear(node(nend),b_1st_type) 
        call clear(node(nend),b_2nd_type) 
        call set(node(nend),b_3rd_type) 
        bc_3(nend)=val 
    else 
        sval=bc_3(nstrt) 
        eval=bc_3(nend) 
        call get_value('Start 3rd-type value? ',sval,  & 
        frmt(nfrmt_tt)) 
        call get_value('End 3rd-type value? ',eval,  & 
        frmt(nfrmt_tt)) 
        cleng=0.0 
        i=istrt 
        do 
			nd=lbn(i) 
			if(i.eq.lnbn) then 
				dsn=lbn(1) 
			else 
				dsn=lbn(i+1) 
			endif 
			call clear(node(nd),b_1st_type) 
			call clear(node(nd),b_2nd_type) 
			call set(node(nd),b_3rd_type) 
			bc_3(nd)=v_lin(0.0,tleng,sval,eval,cleng) 
			dx=x(dsn)-x(nd) 
			dy=y(dsn)-y(nd) 
			cleng=cleng+sqrt(dx**2+dy**2) 
			i=i+1 
			if(i.gt.lnbn) i=1 
			if(i == iend) exit
		end do	 
        call clear(node(nend),b_1st_type) 
        call clear(node(nend),b_2nd_type) 
        call set(node(nend),b_3rd_type) 
        bc_3(nend)=eval 
    endif 

	deallocate(lbn)

end subroutine set_third_seg                                                        
!----------------------------------------------------------------------
subroutine set_third_patch 
    use gb 
	implicit none

	integer :: i 
	real :: val

    call tog_n_clr 
    call p_node_menu 
    !
    val=0.0 
    call get_value('3rd-type value? ',val,frmt(nfrmt_tt)) 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(check(node(i),chosen)) then 
            call clear(node(i),b_1st_type) 
            call clear(node(i),b_2nd_type) 
            call set(node(i),b_3rd_type) 
            bc_3(i)=val 
        endif 
    end do 

end subroutine set_third_patch                                                      
!----------------------------------------------------------------------
subroutine c_bnd_form 
    use gb 
	implicit none

    external c_bnd_form_chk 
	integer :: kexit

    abort=.false. 
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,53,18) 
    call IFormLoad('w',formdir(:frmlen)//'bound.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(505,sn_sz,frmt(nfrmt_gen)) 
    call IFormPutReal(501,bnl_sz,frmt(nfrmt_gen)) 
    call IFormPutMenu(502,frmt,11,nfrmt_ft) 
    call IFormPopUpMenu(502,11) 
    call IFormPutMenu(503,frmt,11,nfrmt_st) 
    call IFormPopUpMenu(503,11) 
    call IFormPutMenu(504,frmt,11,nfrmt_tt) 
    call IFormPopUpMenu(504,11) 
    call iplt_set(iplt,do_bnl) 
    call IFormPutMenu(506,yn,2,iplt) 
    call IFormShow 
    ifinit = 505 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,c_bnd_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('boundary.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IWinClose(1) 
			call IFormGetReal(505,sn_sz) 
			call IFormGetReal(501,bnl_sz) 
			call IFormGetMenu(502,nfrmt_ft) 
			call IFormGetMenu(503,nfrmt_st) 
			call IFormGetMenu(504,nfrmt_tt) 
			call IFormGetMenu(506,iplt) 
			call flag_set(iplt,do_bnl) 
			exit
		end select
	end do
     
end subroutine c_bnd_form                                                           
!----------------------------------------------------------------------
subroutine c_bnd_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield, iexitk
	real :: sn_sz_f, bnl_sz_f

    select case (ifield)
	case (505) 
        call IFormGetReal(505,sn_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,1.0,frmt(nfrmt_gen)) 
        else if(sn_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Node plot size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,1.,frmt(nfrmt_gen)) 
        endif 
    case (501)
        call IFormGetReal(501,bnl_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.0,frmt(nfrmt_gen)) 
        else if(bnl_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Boundary node label size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,.1,frmt(nfrmt_gen)) 
        end if 
    end select 

end subroutine c_bnd_form_chk                                                       
!----------------------------------------------------------------------
subroutine clear_chosen_bc 
    use gb 
	implicit none

	integer :: i

    call p_node_menu 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(check(node(i),chosen)) then 
            call clear(node(i),b_1st_type) 
            call set(node(i),b_2nd_type) 
            call clear(node(i),b_3rd_type) 
            bc_1(i)=0.0 
            bc_2(i)=0.0 
            bc_3(i)=0.0 
        endif 
    end do 

end subroutine clear_chosen_bc                                                      
!----------------------------------------------------------------------
subroutine blset(x1,y1,x0,y0,phi) 
    use gb 
	implicit none

    real :: phi
	real(dr) x1,y1,x0,y0,xdiff,ydiff 
    !
    xdiff=(x0-x1) 
    ydiff=(y0-y1)*xy_ratio 
    !
    !     Check for the 2 special cases where slope approaches infinity
    if(abs(xdiff).lt.1.e-10) then !
        if(y0.gt.y1) then !   0 degrees
            phi=0. 
            call IGrCharJustify('L') 
        else ! 180 degrees
            phi=0. 
            call IGrCharJustify('R') 
        endif 
    else ! can calculate a tan
        phi=atan((ydiff)/(xdiff))*180./pi 
        if(phi.le.0) then 
            if(x1.gt.x0) then 
                phi=90.+phi 
                call IGrCharJustify('L') 
            else 
                phi=90.+phi 
                call IGrCharJustify('R') 
            endif 
        else 
            if(x1.gt.x0) then 
                phi=phi-90. 
                call IGrCharJustify('R') 
            else 
                phi=phi-90. 
                call IGrCharJustify('L') 
            endif 
            !
        endif 
    endif 

end subroutine blset                                                                
!----------------------------------------------------------------------
subroutine node_pick_how(ityp,kexit) 
    use gb 
	implicit none

	integer :: ityp, kexit

	character(8) :: option_list(4)
	option_list=(/	'Segment', &
					'Node', &
					'Patch', &
					'Line' &
					/) 

	ityp=1
	call vmenu(option_list,4,nwx,nwy,'Pick how','npik_how.mnu',ityp) !fred help file out of date
	select case(ityp)
	case (99)  ! user escaped from menu
		kexit=23
	end select

end subroutine node_pick_how                                                        
!------------------------------------------------------------------------
real function v_lin(c1,c2,v1,v2,cpnt) 
	implicit none
	real v1, v2, cpnt, c1, c2
    v_lin=v1+(v2-v1)*(cpnt-c1)/(c2-c1) 
end function v_lin                                                                  
!----------------------------------------------------------------------
subroutine show_node_bc 
    use gb 
	implicit none

	integer :: nde

    logical :: right 
    real(dr) xm,ym 

    call InPopup('on') 
    call IGrCharSize(.4,.4) 
    do
		call mouse_show_read(xm,ym,right,'bnshow.mse') 
		if (right) exit
		
		call find_node(xm,ym,nde) 
		call mess_laf 
		call IWinOpen(999,1,66,3)
		call IWinOutStringXY(2,1,'NODE:') 
		call IWinOutIntegerXY(8,1,nde,8) 
		if(check(node(nde),b_1st_type)) then 
			call IWinOutStringXY(2,2,'First-type node value') 
			call IWinOutRealXY(24,2,bc_1(nde),frmt(nfrmt_ft)) 
		else if(check(node(nde),b_2nd_type)) then 
			call IWinOutStringXY(2,2,'Second-type node value ') 
			call IWinOutRealXY(24,2,bc_2(nde),frmt(nfrmt_st)) 
		else if(check(node(nde),b_3rd_type)) then 
			call IWinOutStringXY(2,2,'Third-type node value') 
			call IWinOutRealXY(24,2,bc_3(nde),frmt(nfrmt_tt)) 
		endif 
		call IWinOutCentre(3,'Press any key to continue') 
		call key_pause 
		call IGrPlotMode('N') 
		call IWinClose(1) 
    end do

end subroutine show_node_bc                                                         
!----------------------------------------------------------------------
subroutine plot_bnode_type 
    use gb 
	implicit none

	integer :: i, j
	real :: phi
    logical, allocatable ::  n_done(:) 

    allocate(n_done(nn), stat=ialloc)
	call check_alloc(ialloc,'plot_bnode_type work array') 
    !
    call IGrCharJustify('L') 
    call IGrCharRotate(0.0) 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
        n_done(i)=.false. 
        if(.not. check(node(i),any_bndy)) then 
            if(check(node(i),b_1st_type)) then 
                call draw_node(i,cyan,sn_sz) 
                if(do_bnl) call plabel(bc_1(i),sngl(x(i)),sngl(y(i)),  & 
                nfrmt_ft,bnl_sz,white) 
            else if(check(node(i),b_2nd_type)) then 
                if(abs(bc_2(i)).gt.1.e-37) then 
                    call draw_node(i,red,sn_sz) 
                    if(do_bnl) call plabel(bc_2(i),sngl(x(i)),sngl(y(i)),  & 
                    nfrmt_st,bnl_sz,white) 
                else 
                    call draw_node(i,pale_grey,sn_sz) 
                endif 
            else if(check(node(i),b_3rd_type)) then 
                call draw_node(i,green,sn_sz) 
                if(do_bnl) call plabel(bc_3(i),sngl(x(i)),sngl(y(i)),  & 
                nfrmt_tt,bnl_sz,white) 
                !          else
                !            call draw_node(i,pale_grey,sn_sz)
            endif 
        endif 
    end do 
    !
    do  j=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        do  i=1,nbn(j)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
            nd=bn(j,i) 
            if(.not. n_done(nd)) then 
                usn=bn(j,i-1) 
                call blset(x(usn),y(usn),x(nd),y(nd),phi) 
                call IGrCharRotate(phi) 
                if(check(node(nd),b_1st_type)) then 
                    n_done(nd)=.true. 
                    call draw_node(nd,cyan,sn_sz) 
                    if(do_bnl) call plabel(bc_1(nd),sngl(x(nd)),sngl(y(nd)),  & 
                    nfrmt_ft,bnl_sz,white) 
                else if(check(node(nd),b_2nd_type)) then 
                    if(abs(bc_2(nd)).gt.1.e-37) then 
                        n_done(nd)=.true. 
                        call draw_node(nd,red,sn_sz) 
                        if(do_bnl)call plabel(bc_2(nd),sngl(x(nd)),  & 
                        sngl(y(nd)),nfrmt_st,bnl_sz,white) 
                    else 
                        n_done(nd)=.true. 
                        call draw_node(nd,pale_grey,sn_sz) 
                    endif 
                else if(check(node(nd),b_3rd_type)) then 
                    n_done(nd)=.true. 
                    call draw_node(nd,green,sn_sz) 
                    if(do_bnl)call plabel(bc_3(nd),sngl(x(nd)),sngl(y(nd)),  & 
                    nfrmt_tt,bnl_sz,white) 
                endif 
            endif 
        end do 
    end do 
    call IGrCharRotate(0.0) 

    deallocate(n_done)

end subroutine plot_bnode_type                                                      
!------------------------------------------------------------------------
subroutine plabel3(nval,xp,yp,sz,ncol) 
    use gb 
	implicit none

	integer :: nval, ncol, istrt, iend
	real :: sz
	real(dr) :: xp, yp 

    character*4 :: nlabel 
    !
    call igrcharsize(cx*sz,cy*sz) 
    call igrcolourn(ncol) 
    if(nval.gt.999) then 
        call integertostring(nval,nlabel,'(i4)') 
    else if(nval.gt.99) then 
        call integertostring(nval,nlabel,'(i3)') 
    else if(nval.gt.9) then 
        call integertostring(nval,nlabel,'(i2)') 
    else 
        call integertostring(nval,nlabel,'(i1)') 
    endif 
    call ilocatestring(nlabel,istrt,iend) 
    call igrcharout(sngl(xp),sngl(yp),' '//nlabel(istrt:iend)//' ') 

end subroutine plabel3                                                              
!------------------------------------------------------------------------
subroutine plabel2(val1,nval2,xp,yp,nfrmt,sz,ncol) 
    use gb 
	implicit none

	integer :: nval2, ncol, istrt, iend, nfrmt
	real :: val1,  sz, xp, yp 
    character*20 :: fmt_str,label 
    character*20 :: rlabel 
    character*2  :: nlabel 
    !
    call IGrCharSize(cx*sz,cy*sz) 
    call IGrColourN(ncol) 
    rlabel=fmt_str(val1,nfrmt) 
    if(nval2.gt.9) then 
        call IntegerToString(nval2,nlabel,'(i2)') 
    else 
        call IntegerToString(nval2,nlabel,'(i1)') 
    endif 
    call ILocateString(rlabel,istrt,iend) 
    label=rlabel(istrt:iend)//','//nlabel 
    call ILocateString(label,istrt,iend) 
    call IGrCharOut(xp,yp,' '//label(istrt:iend)//' ') 

end subroutine plabel2                                                              
!----------------------------------------------------------------------
subroutine check_save_bnd(same) 
    use gb 
	implicit none

    logical same 
    if(.not. same) then 
        if(yesno(' Save changes to boundary conditions? ',1)) then 
            call save_bnd 
        endif 
    endif 

end subroutine check_save_bnd                                                       
!----------------------------------------------------------------------
subroutine save_bnd 
    use gb 
	implicit none

	integer :: i, len
     
    abort=.false. 

	do 
		call get_pname('Boundary condition file name ',cur_bnd_name) 
		if(abort) return 
     
		len=len_trim(cur_bnd_name) 
		ofile=cur_prefix(:flen)//'.bc.'//cur_bnd_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if

	end do
     
    open(9,file=ofile,status='unknown',form='unformatted') 
    write(9) cur_bnd_name 
    do i=1,nn 
        write(9) node(i) 
    end do 
    write(9) (bc_1(i),bc_2(i),bc_3(i),i=1,nn) 

    close(9) 
    call IWinClose(1) 

    saved=.true. 

end subroutine save_bnd                                                             
!----------------------------------------------------------------------
subroutine read_bnd 
    use gb 
	implicit none

	integer :: i, itrunc 
    integer :: ifil, ifil_old,  nfil             
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.bc.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No boundary condition files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'BC prefix_list array') 
    itrunc=index(file_list(1),'.bc.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+4:) 
    end do 
     
    ifil_old=ifil 
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Boundary condition files ','boundary.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_bnd_name=file_list(ifil)(itrunc+4:) 
		call read_bnd_file(file_list(ifil)) 
    end select
	
    deallocate(prefix_list) 
     
end subroutine read_bnd                                                             
!----------------------------------------------------------------------
subroutine read_bnd_file(ifile) 
    use gb 
	implicit none

    integer :: i, node_dum 
    character(*) :: ifile 
    character(80)       :: dummy 
     
    open(9,file=ifile,status='unknown',form='unformatted') 
    read(9) dummy 
    do i=1,nn 
        read(9) node_dum 
        if(check(node_dum,b_1st_type)) then 
            call set(node(i),b_1st_type) 
            call clear(node(i),b_2nd_type) 
            call clear(node(i),b_3rd_type) 
        else if(check(node_dum,b_2nd_type)) then 
            call set(node(i),b_2nd_type) 
            call clear(node(i),b_1st_type) 
            call clear(node(i),b_3rd_type) 
        else if(check(node_dum,b_3rd_type)) then 
            call set(node(i),b_3rd_type) 
            call clear(node(i),b_1st_type) 
            call clear(node(i),b_2nd_type) 
        else 
            call set(node(i),b_2nd_type) 
            call clear(node(i),b_1st_type) 
            call clear(node(i),b_3rd_type) 
            bc_2(i)=0.0 
        endif 
    end do 
    read(9) (bc_1(i),bc_2(i),bc_3(i),i=1,nn) 
     
    close(9) 

end subroutine read_bnd_file                                                        
!----------------------------------------------------------------------
subroutine read_bnd_file_ascii(ifile) 
    use gb 
	implicit none

    integer :: i, node_dum 
    character(*) :: ifile 
    character(80)       :: dummy 
     
    open(9,file=ifile,status='unknown',form='formatted') 
    read(9,'(a)') dummy 
    do i=1,nn 
        read(9,*) node_dum 
        if(check(node_dum,b_1st_type)) then 
            call set(node(i),b_1st_type) 
            call clear(node(i),b_2nd_type) 
            call clear(node(i),b_3rd_type) 
        else if(check(node_dum,b_2nd_type)) then 
            call set(node(i),b_2nd_type) 
            call clear(node(i),b_1st_type) 
            call clear(node(i),b_3rd_type) 
        else if(check(node_dum,b_3rd_type)) then 
            call set(node(i),b_3rd_type) 
            call clear(node(i),b_1st_type) 
            call clear(node(i),b_2nd_type) 
        else 
            call set(node(i),b_2nd_type) 
            call clear(node(i),b_1st_type) 
            call clear(node(i),b_3rd_type) 
            bc_2(i)=0.0 
        endif 
    end do 
    read(9,*) (bc_1(i),bc_2(i),bc_3(i),i=1,nn) 
     
    close(9) 

end subroutine read_bnd_file_ascii                                                  
!----------------------------------------------------------------------
subroutine export_bnd 
    use gb 
	implicit none

	integer :: i, ncon, nflx, nthrd, len

    !     calculate the number of first, second and third-type boundary nodes
    ncon=0 
    nflx=0 
    nthrd=0 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
        if(check(node(i),b_1st_type)) then 
            ncon=ncon+1 
        endif 
        if(check(node(i),b_2nd_type) .and.  & 
        abs(bc_2(i)).gt.1.e-37) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            nflx=nflx+1 
        endif 
        if(check(node(i),b_3rd_type)) then 
            nthrd=nthrd+1 
        endif 
    end do 
     
    abort=.false. 
    
	do
		call get_pname('Boundary condition file name ',cur_bnd_name) 
		if(abort) return 
     
     
		len=len_trim(cur_bnd_name) 
		ofile=cur_prefix(:flen)//'.bc_exported.'//  & 
		cur_bnd_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if

	end do

    call message(' Saving file '//ofile) 
    open(9,file=ofile,form='formatted') 
    write(9,'(a)') cur_bnd_name 
    write(9,*) ncon,'  first-type nodes ' 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
        if(check(node(i),b_1st_type)) then 
            write(9,*) i,bc_1(i) 
        endif 
    end do 
    write(9,*) nflx,' non-zero second-type nodes' 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
        if(check(node(i),b_2nd_type) .and.  & 
        abs(bc_2(i)).gt.1.e-37) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            write(9,*) i,bc_2(i) 
        endif 
    end do 
    write(9,*) nthrd,'  third-type nodes ' 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
        if(check(node(i),b_3rd_type)) then 
            write(9,*) i,bc_3(i) 
        endif 
    end do 
    close(9) 
    call IWinClose(1) 
    saved=.true. 

end subroutine export_bnd                                                           
!----------------------------------------------------------------------
subroutine save_sfunc 
    use gb 
	implicit none

	integer :: i, n1, n2, nus, nds
     
    !     count the two types of sf nodes
    n1=0 
    n2=0 
    do  i=1,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        nus=obn(i-1) 
        if(i.lt.onbn) then 
            nds=obn(i+1) 
        else 
            nds=obn(1) 
        endif 
        if(check(node(nus),b_1st_type) .and.  & 
        check(node(nds),b_1st_type)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            n2=n2+1 
        else 
            n1=n1+1 
        endif 
    end do 
     
    if(flen.eq.0) then 
        call get_prefix 
        if(abort) return 
    endif 
     
    !     write the results to file
    ofile=cur_prefix(:flen)//'.flow2d_stream_bc.'//cur_bnd_name 
    open(98,file=ofile,status='unknown', form='formatted') 
    write(98,*) 'Stream function boundary' 
    write(98,*) n1,'  first-type sf' 
    do  i=1,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        nus=obn(i-1) 
        if(i.lt.onbn) then 
            nds=obn(i+1) 
        else 
            nds=obn(1) 
        endif 
        if(.not.(check(node(nus),b_1st_type) .and.  & 
        check(node(nds),b_1st_type))) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            write(98,*) obn(i),bc_2(obn(i)) 
        endif 
    end do 
    write(98,*) n2,'  second-type sf' 
    do  i=1,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        nus=obn(i-1) 
        if(i.lt.onbn) then 
            nds=obn(i+1) 
        else 
            nds=obn(1) 
        endif 
        if(check(node(nus),b_1st_type) .and.  & 
        check(node(nds),b_1st_type)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            write(98,*) obn(i),(bc_1(nds)-bc_1(nus))/2.0 
        endif 
    end do 
    close(98) 

end subroutine save_sfunc                                                           
!----------------------------------------------------------------------
subroutine save_ltg3 
    use gb 
	implicit none

	integer :: i, nbc3, n1, n2, nel
	real(dr) :: vnorm 

    integer,allocatable :: nelk(:),n1k(:),n2k(:) 
	real,allocatable ::  vnormk(:) 

	allocate(nelk(nb_cur),n1k(nb_cur),n2k(nb_cur),vnormk(nb_cur),stat=ialloc)
	call check_alloc(ialloc,'flux_leaving work arrays') 
     
    nbc3=0 
    do  i=1,onbn-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        n1=obn(i) 
        n2=obn(i+1) 
        if(check(node(n1),b_3rd_type) .and.  & 
        check(node(n2),b_3rd_type)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            call find_bel(n1,n2,nel) 
            call calc_vnorm(nel,n1,n2,vnorm) 
            if(vnorm.gt.0.0) then 
                nbc3=nbc3+1 
                nelk(nbc3)=nel 
                n1k(nbc3)=n1 
                n2k(nbc3)=n2 
                vnormk(nbc3)=vnorm 
            endif 
        endif 
    end do 
     
    n1=obn(onbn) 
    n2=obn(1) 
    if(check(node(n1),b_3rd_type) .and.  & 
    check(node(n2),b_3rd_type)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
        call find_bel(n1,n2,nel) 
        call calc_vnorm(nel,n1,n2,vnorm) 
        if(vnorm.gt.0.0) then 
            nbc3=nbc3+1 
            nelk(nbc3)=nel 
            n1k(nbc3)=n1 
            n2k(nbc3)=n2 
            vnormk(nbc3)=vnorm 
        endif 
    endif 
     
    ofile=cur_prefix(:flen)//'.ltg3_bc.'//cur_bnd_name 
    open(98,file=ofile,status='unknown', form='formatted') 
    write(98,*) nbc3 
    if(nbc3.gt.0) then 
        do i=1,nbc3 
            write(98,*) nelk(i),n1k(i),n2k(i),vnormk(i),bc_3(n1k(i)) 
        end do 
    endif 
    close(98) 


	deallocate(nelk,n1k,n2k,vnormk)

end subroutine save_ltg3                                                            
!----------------------------------------------------------------------
subroutine find_bel(n1,n2,nel) 
    use gb 
	implicit none

	integer :: i, n1, n2, nel

    logical found 
     
    do i=1,ne
		if(in(i,1).eq.n1) then 
			if(in(i,2).eq.n2) then 
				found=.true. 
				nel=i 
			endif 
			if(in(i,3).eq.n2) then 
				found=.true. 
				nel=i 
			endif 
		endif 
		if(in(i,1).eq.n2) then 
			if(in(i,2).eq.n1) then 
				found=.true. 
				nel=i 
			endif 
			if(in(i,3).eq.n1) then 
				found=.true. 
				nel=i 
			endif 
		endif 
     
		if(.not. found) then 
			if(in(i,2).eq.n1) then 
				if(in(i,1).eq.n2) then 
					found=.true. 
					nel=i 
				endif 
				if(in(i,3).eq.n2) then 
					found=.true. 
					nel=i 
				endif 
			endif 
			if(in(i,2).eq.n2) then 
				if(in(i,1).eq.n1) then 
					found=.true. 
					nel=i 
				endif 
				if(in(i,3).eq.n1) then 
					found=.true. 
					nel=i 
				endif 
			endif 
		endif 
     
		if(.not. found) then 
			if(in(i,3).eq.n1) then 
				if(in(i,1).eq.n2) then 
					found=.true. 
					nel=i 
				endif 
				if(in(i,2).eq.n2) then 
					found=.true. 
					nel=i 
				endif 
			endif 
			if(in(i,3).eq.n2) then 
				if(in(i,1).eq.n1) then 
					found=.true. 
					nel=i 
				endif 
				if(in(i,2).eq.n1) then 
					found=.true. 
					nel=i 
				endif 
			endif 
		endif 

		if(found) exit
    
	end do

end subroutine find_bel                                                             
!----------------------------------------------------------------------
subroutine calc_vnorm(nel,n1,n2,vnorm) 
    use gb 
	implicit none

	integer :: n1, n2, nel
	real(dr) :: xv, yv
	real(dr) :: vnorm, a, b, c
    logical :: entering 
     
    xv=x(n1)+evx(nel) 
    yv=y(n1)+evy(nel) 
     
    entering=.false. 
    vnorm=0.0 
    call direct(xv,yv,x(n1),y(n1),x(n2),y(n2),entering) 
    if(entering) then 
        if(abs(x(n2)-x(n1)).gt.0.0) then 
            a=(y(n2)-y(n1))/(x(n2)-x(n1)) 
            b=-1.0 
            c=y(n1)-a*x(n1) 
            vnorm=abs((a*xv+b*yv+c)/(sqrt(a**2+b**2))) 
        else 
            vnorm=abs(evx(nel)) 
        endif 
    endif 

end subroutine calc_vnorm                                                           
