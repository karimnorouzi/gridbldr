!----------------------------------------------------------------------
subroutine relax_surface 
    use gb 
	implicit none

	integer :: i, j
    real :: zm 
     
    call message(' Relaxing surface...please wait ') 
     
    call node_connections 
    10    continue 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        zm=0.0 
        do  j=1,nicon(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            zm=zm+nprop(icon(i,j)) 
        end do 
        nprop(i)=zm/nicon(i) 
    end do 
    call IWinClose(1) 

end subroutine relax_surface                                                        
!----------------------------------------------------------------------
subroutine tog_n_list_file 
    use gb 
	implicit none

	integer :: i, nde, itrunc
	integer :: nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
    character(80) :: cur_list_file     

    nfil=maxfil
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,'*.nlist',file_list,nfil) !fred .list assumed for list files
     
    if(nfil.le.0) then 
        call range_error('File error','No list files exist',' ') 
        abort=.true. 
        return 
    endif 

    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'nlist prefix_list array') 
    do i=1,nfil 
		itrunc=index(file_list(i),'.nlist')-1 
        prefix_list(i)=file_list(i)(:itrunc) 
    end do 
     
	ifil_old=ifil
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Node list files ','list.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_list_file=file_list(ifil) 
     
		open(98,file=cur_list_file,status='old',form='formatted') 
		call message(' Reading file '//cur_list_file//'Please wait ') 
     
		read_list: do 
			read(98,*,iostat=status) nde 
			if(status /= 0) exit read_list 

			call n_toggle(nde) 

		end do read_list 
     
     
		close(98) 
		call IWinClose(1) 
	end select

end subroutine tog_n_list_file                                                      
!----------------------------------------------------------------------
subroutine tog_n_line 
    use gb 
	implicit none

	integer :: i, j, node1, node2, ncount, ntest, keep_node
	real(dr) :: x1, y1, x2, y2, dwork, dkeep, dtest  

    do i=1,maxint 
        nlist(i)=0 
    enddo 
     
    !     Get connections
    call node_connections 
    !
    abort=.false. 
    call pick_node(node1) 
    if(abort) return 
    call draw_node(node1,blue,sn_sz) 
    call pick_node(node2) 
    if(abort) then 
        if(check(node(node1),chosen)) then 
            call draw_node(node1,yellow,sn_sz) 
        else 
            call draw_node(node1,pale_grey,sn_sz) 
        endif 
        return 
    endif 
    call n_toggle(node1) 
     
    x1=x(node1) 
    y1=y(node1) 
    x2=x(node2) 
    y2=y(node2) 
    dwork=sqrt((x1-x2)**2+(y1-y2)**2) 
     
    !     Loop over nodes connected to node1
    ncount=1 
    nlist(ncount)=node1 
	do
		dkeep=1.e20 
		do j=1,nicon(node1) 
			ntest=icon(node1,j) 
			dtest=sqrt((x(ntest)-x2)**2+(y(ntest)-y2)**2) 
			if(dtest.lt.dkeep) then 
				keep_node=ntest 
				dkeep=dtest 
			endif 
		end do 
     
		call n_toggle(keep_node) 
		node1=keep_node 
		ncount=ncount+1 
		nlist(ncount)=node1 
		if(node1 == node2) exit 
	end do
     
    nnlist=ncount 

end subroutine tog_n_line                                                           
!----------------------------------------------------------------------
subroutine tog_n_within_ovr 
    use gb 
	implicit none

	integer :: i

    logical :: in_poly 
	integer :: npoly
	real(dr), allocatable ::  xpoly(:),ypoly(:) 
     
    ! Pick which overlay to use
    call read_overlay 

    if(nnovr <= 0) return 
     
    
    npoly=0 
     
    get_npoly: do i=2,nnovr 
        if(abs(xo(i)-xo(1)).gt.1.e-5) then ! valid utm so add if OK
			npoly=npoly+1     
        else ! end of first polyline ie. -999. -999.
            exit get_npoly
        endif 
    end do get_npoly

	allocate(xpoly(npoly),ypoly(npoly),stat=status)
	if(status /= 0) then
		write(*,*) 'ALLOCATION ERROR: Arrays xpoly, ypoly'
		stop
	endif

	do i=1,npoly
		xpoly(i)=xo(i+1)
		ypoly(i)=yo(i+1)
	end do

	do i=1,nn
		if(in_poly(npoly,xpoly,ypoly,x(i),y(i))) then
			call n_toggle(i) 
		endif
	end do

end subroutine tog_n_within_ovr                                                   
!----------------------------------------------------------------------
subroutine tog_n_closest_to_ovr 
    use gb 
	implicit none

	integer :: i
	integer :: nde

    ! Pick which overlay to use
    call read_overlay 

    if(nnovr <= 0) return 
     
    do i=2,nnovr 
        if(abs(xo(i)-xo(1)).gt.1.e-5) then ! valid utm so toggle closest node
			call find_node(xo(i),yo(i),nde) 
			call n_toggle(nde) 
        endif 
    end do 

end subroutine tog_n_closest_to_ovr                                                   
!----------------------------------------------------------------------
subroutine tog_n_within_gen 
    use gb 
	implicit none

	integer :: i

    logical :: in_poly 
	integer :: npoly
	real(dr), allocatable ::  xpoly(:),ypoly(:) 
     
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
	
	close(8)     

	npoly=onbn_in+1
	allocate(xpoly(npoly),ypoly(npoly),stat=status)
	if(status /= 0) then
		write(*,*) 'ALLOCATION ERROR: Arrays xpoly, ypoly'
		stop
	endif

	do i=1,npoly
		xpoly(i)=x_in(obn_in(i-1))
		ypoly(i)=y_in(obn_in(i-1))
	end do


	do i=1,nn
		if(in_poly(npoly,xpoly,ypoly,x(i),y(i))) then
			call n_toggle(i) 
		endif
	end do

end subroutine tog_n_within_gen                                                   
!----------------------------------------------------------------------
subroutine expand_n_chosen 
    use gb 
	implicit none

	integer :: i

	logical :: flag(nn)

	flag(:)=.false.

	do i=1,ne
		if(check(node(in(i,1)),chosen) .or. check(node(in(i,2)),chosen) .or. check(node(in(i,3)),chosen)) then
			flag(in(i,1))=.true. 
			flag(in(i,2))=.true. 
			flag(in(i,3))=.true. 
		endif
	end do		     

	do i=1,nn
		if(flag(i)) then
			call set(node(i),chosen)
		endif
	end do		     


end subroutine expand_n_chosen                                                          
!----------------------------------------------------------------------
subroutine tog_n_within_raster 
    use gb 
	implicit none

	integer :: i, j, k
	logical :: foundx, foundy
	real :: y1, y2, y3, y4

	if(.not. have_raster) then
		call read_raster
	endif	 

	! toggle nodes if in raster cell with no missing values
    do i=1,nn 
        ! find x column
        j=0 
        foundx=.false. 
        do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
            j=j+1 
            if(x(i).ge.demx(j) .and. x(i).le.demx(j+1)) then 
                foundx=.true. 
            endif 
        end do 
         
        ! find y row
        k=0 
        foundy=.false. 
        do while ((k.lt.nydem-1) .and. (.not. foundy)) 
            k=k+1 
            if(y(i).ge.demy(k) .and. y(i).le.demy(k+1)) then 
                foundy=.true. 
            endif 
        end do 
         
        if(foundx .and. foundy) then 
            y1=elev(j,k) 
            y2=elev(j+1,k) 
            y3=elev(j+1,k+1) 
            y4=elev(j,k+1) 
			if(y1 /= vmiss .and. y2 /= vmiss .and. &
			   y3 /= vmiss .and. y4 /= vmiss) then  ! no missing values, set
			    call n_toggle(i) 
			endif
        endif 
         
    end do 


end subroutine tog_n_within_raster                                                         
!----------------------------------------------------------------------
subroutine convert_nch_ascii 
    use gb 
	implicit none

	integer :: k, itrunc, len
	integer :: nfil
    character(80) :: file_list(maxfil) 

    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.nchos.'//'*',file_list,nfil) 
     
    if(nfil.le.0) return 
     
    itrunc=index(file_list(1),'.nchos.') 
     
    do k=1,nfil 
        len=len_trim(file_list(k)) 
        call read_nch_file(file_list(k)(:len),.true.) 
         
        cur_nch_name=file_list(k)(itrunc+7:) 
        ofile=cur_prefix(:flen)//'.ascii_nchos.'//cur_nch_name 
        call save_nch_file_ascii(ofile) 
    end do 

end subroutine convert_nch_ascii                                                    
!----------------------------------------------------------------------
subroutine read_n_chosen 
    use gb 
	implicit none

    integer :: i, itrunc
	integer :: nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
	character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.nchos.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No chosen node files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'Nchos prefix_list array') 
    itrunc=index(file_list(1),'.nchos.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+7:) 
    end do 

	ifil_old=ifil
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Chosen node files ','nchosen.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_nch_name=file_list(ifil)(itrunc+7:) 
		call read_nch_file(file_list(ifil),.false.) 
	end select
     
    deallocate(prefix_list) 
     
end subroutine read_n_chosen                                                        
!----------------------------------------------------------------------
subroutine read_nch_file(ifile,quiet) 
    use gb 
	implicit none

	integer :: i, ityp2, my_IMenuTwo
    character(*) :: ifile 
	logical :: quiet

    logical,allocatable :: togon(:) 
    allocate(togon(nn),stat=ialloc) 
    call check_alloc(ialloc,'Chosen node arrays') 
     
    open(9,file=ifile,status='unknown',form='unformatted') 
    read(9,iostat=status) cur_nch_name 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read header, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif
    
	read(9,iostat=status) (togon(i),i=1,nn) 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read chosen node data, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif

	if(quiet) then
		do i=1,nn 
			call clear(node(i),chosen) 
			if(togon(i)) then 
				call set(node(i),chosen) 
			endif 
		end do 
	else
		ityp2=my_IMenuTwo('Replace','Toggle','Treat chosen node set how? ',1,1) 
		if(ityp2.eq.1) then 
			do i=1,nn 
				call clear(node(i),chosen) 
				if(togon(i)) then 
					call set(node(i),chosen) 
				endif 
			end do 
			call do_screen_plot 
		else if(ityp2.eq.2) then 
			do i=1,nn 
				if(togon(i)) then 
					call n_toggle(i) 
				endif 
			end do 
		endif
	endif 

    close(9) 

end subroutine read_nch_file                                                        
!----------------------------------------------------------------------
subroutine read_n_chosen_ascii 
    use gb 
	implicit none

	integer :: i, itrunc
	integer :: nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.ascii_nchos.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No chosen node files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'Nchos prefix_list array') 
    itrunc=index(file_list(1),'.ascii_nchos.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+13:) 
    end do 
     
	ifil_old=ifil
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Chosen node files ','nchosen.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_nch_name=file_list(ifil)(itrunc+13:) 
		call read_nch_file_ascii(file_list(ifil)) 
	end select

    deallocate(prefix_list) 

end subroutine read_n_chosen_ascii                                                  
!----------------------------------------------------------------------
subroutine read_nch_file_ascii(ifile) 
    use gb 
	implicit none

	integer :: i, ityp2, my_IMenuTwo
    character(*) :: ifile 
     
    logical,allocatable :: togon(:) 
    allocate(togon(nn),stat=ialloc) 
    call check_alloc(ialloc,'Chosen node arrays') 

    open(9,file=ifile,status='unknown',form='formatted') 
    read(9,'(a)',iostat=status) cur_nch_name 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read header, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif

    read(9,*,iostat=status) (togon(i),i=1,nn) 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read chosen node data, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif
	
	
	ityp2=my_IMenuTwo('Replace','Toggle','Treat chosen node set how? ',1,1) 
	if(ityp2.eq.1) then 
		do i=1,nn 
			call clear(node(i),chosen) 
			if(togon(i)) then 
				call set(node(i),chosen) 
			endif 
		end do 
		call do_screen_plot 
	else if(ityp2.eq.2) then 
		do i=1,nn 
			if(togon(i)) then 
				call n_toggle(i) 
			endif 
		end do 
	endif 
     
    close(9) 
    deallocate(togon) 

end subroutine read_nch_file_ascii                                                  
!----------------------------------------------------------------------
subroutine save_n_chosen 
    use gb 
	implicit none

	integer :: len, i

    abort=.false. 
    
	do 
		call get_pname('Chosen node file prefix ',cur_nch_name) 
		if(abort) return 
     
		len=len_trim(cur_nch_name) 
		ofile=cur_prefix(:flen)//'.nchos.'//cur_nch_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	end do
     
    CALL message(' Saving '//ofile) 
    open(9,file=ofile,status='unknown',form='unformatted') 
    write(9) cur_nch_name 
    write(9) (check(node(i),chosen),i=1,nn) 
    close(9) 
    call IWinClose(1) 

end subroutine save_n_chosen                                                        
!----------------------------------------------------------------------
subroutine save_nch_file_ascii(filename) 
    use gb 
	implicit none

	integer :: i
    character(*) :: filename 
     
    open(9,file=filename,status='unknown',form='formatted') 
    write(9,'(a)') cur_nch_name 
    write(9,*) (check(node(i),chosen),i=1,nn) 
    close(9) 

end subroutine save_nch_file_ascii                                                  
!----------------------------------------------------------------------
subroutine convert_nprp_ascii 
    use gb 
	implicit none

	integer :: k, itrunc, len 
	integer :: nfil
    character(80) :: file_list(maxfil) 

    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.nprop.'//'*',file_list,nfil) 
     
    if(nfil.le.0) return 
     
    itrunc=index(file_list(1),'.nprop.') 
     
    do k=1,nfil 
        len=len_trim(file_list(k)) 
        call read_nprp_file(file_list(k)(:len)) 
         
        cur_nprp_name=file_list(k)(itrunc+7:) 
        ofile=cur_prefix(:flen)//'.ascii_nprop.'//cur_nprp_name 
        call save_nprp_file_ascii(ofile) 
    end do 

end subroutine convert_nprp_ascii                                                   
!----------------------------------------------------------------------
subroutine read_nprp 
    use gb 
	implicit none

	integer :: i, itrunc, ncf_calc
	integer ::  nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.nprop.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No node property files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'Nprop prefix_list array') 
    itrunc=index(file_list(1),'.nprop.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+7:) 
    end do 
     
	ifil_old=ifil
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Node property files ','nprp.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_nprp_name=file_list(ifil)(itrunc+7:) 
		call read_nprp_file(file_list(ifil)) 
     
		if(fills) then 
			call fill_params(nprop,nn,ncf_calc,ncfill_tot,isort_n) 
		endif 
	end select

     
    deallocate(prefix_list) 
     
end subroutine read_nprp                                                            
!----------------------------------------------------------------------
subroutine read_nprp_file(ifile) 
    use gb 
	implicit none

	integer :: i

    character(*) :: ifile 
    character(80)       :: dummy 
     
    open(9,file=ifile,status='unknown',form='unformatted') 
    read(9) dummy 

    read(9,iostat=status) (nprop(i),i=1,nn)  
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read node property, file:',ifile) 
	    abort=.true. 
		close(9) 
		return
	endif

    read(9,iostat=status) cmin_n,cmax_n,cint_n,ncol_tot 
	if(status /= 0) then 
		call range_error('FILE READ:','Generating default contouring information, file:',ifile) 
		contours=.true. 
		fills=.false. 
		call set_cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_tot) 
		close(9) 
		return
	endif

    read(9) contours,fills 
    read(9) do_ncontours,do_ncolours 
    read(9) xprop,yprop,propl_sz,propl_ang 
    read(9) nfrmt_func 
    !       legend parameters
    read(9) xcbar_min,ycbar_min,xcbar_max,ycbar_max 
    read(9) cbartl_x,cbarl_sz 
    read(9) nfrmt_cbar 
    read(9) xfbar_min,yfbar_min,xfbar_max,yfbar_max 
    read(9) fbartl_x,fbarl_sz 
    read(9) nfrmt_fbar 
    read(9) ncfill_tot 
    read(9) isort_n 
     
    close(9) 

end subroutine read_nprp_file                                                       
!----------------------------------------------------------------------
subroutine read_nprp_file_ascii(ifile) 
    use gb 
	implicit none

	integer :: i, ncf_calc
    character(*) :: ifile 
     
    open(9,file=ifile,status='unknown',form='formatted') 
    read(9,'(a)') cur_nprp_name 
    
	read(9,*,iostat=status) (nprop(i),i=1,nn)  
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read node property, file:',ifile) 
	    abort=.true. 
		close(9) 
		return
	endif

    read(9,*,iostat=status) cmin_n,cmax_n,cint_n,ncol_tot 
	if(status /= 0) then 
		call range_error('FILE READ:','Generating default contouring information, file:',ifile) 
		contours=.true. 
		fills=.false. 
		call set_cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_tot) 
		close(9) 
		return
	endif

    read(9,*) contours,fills 
    read(9,*) do_ncontours,do_ncolours 
    read(9,*) xprop,yprop,propl_sz,propl_ang 
    read(9,*) nfrmt_func 
    !       legend parameters
    read(9,*) xcbar_min,ycbar_min,xcbar_max,ycbar_max 
    read(9,*) cbartl_x,cbarl_sz 
    read(9,*) nfrmt_cbar 
    read(9,*) xfbar_min,yfbar_min,xfbar_max,yfbar_max 
    read(9,*) fbartl_x,fbarl_sz 
    read(9,*) nfrmt_fbar 
    read(9,*) ncfill_tot 
    read(9,*) isort_n 

	close(9) 
     
    if(fills) then 
        call fill_params(nprop,nn,ncf_calc,ncfill_tot,isort_n) 
    endif 

end subroutine read_nprp_file_ascii                                                 
!----------------------------------------------------------------------
subroutine save_nprp 
    use gb 
	implicit none

	integer :: i, len

    abort=.false. 
    do 
		call get_pname('Node property file name ',cur_nprp_name) 
		if(abort) return 
     
		len=len_trim(cur_nprp_name) 
		ofile=cur_prefix(:flen)//'.nprop.'//cur_nprp_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	end do
     
    CALL message(' Saving '//ofile) 
    open(9,file=ofile,status='unknown',form='unformatted') 
    write(9) cur_nprp_name 
    write(9) (nprop(i),i=1,nn) 
    if(cint_n.lt.1.e-20) then 
        call set_cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_tot) 
    endif 
    write(9) cmin_n,cmax_n,cint_n,ncol_tot 
    write(9) contours,fills 
    write(9) do_ncontours,do_ncolours 
    write(9) xprop,yprop,propl_sz,propl_ang 
    write(9) nfrmt_func 
    !       legend parameters
    write(9) xcbar_min,ycbar_min,xcbar_max,ycbar_max 
    write(9) cbartl_x,cbarl_sz 
    write(9) nfrmt_cbar 
    write(9) xfbar_min,yfbar_min,xfbar_max,yfbar_max 
    write(9) fbartl_x,fbarl_sz 
    write(9) nfrmt_fbar 
    write(9) ncfill_tot 
    write(9) isort_n 
    close(9) 
    call IWinClose(1) 

    saved=.true. 

end subroutine save_nprp                                                            
!----------------------------------------------------------------------
subroutine save_nprp_file_ascii(filename) 
    use gb 
	implicit none

    integer :: i
	character(*) :: filename 
     
    open(9,file=filename,status='unknown',form='formatted') 
    write(9,'(a)') cur_nprp_name 
    write(9,'(4g20.8)') (nprop(i),i=1,nn) 
    if(cint_n.lt.1.e-20) then 
        call set_cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_tot) 
    endif 
    write(9,*) cmin_n,cmax_n,cint_n,ncol_tot 
    write(9,*) contours,fills 
    write(9,*) do_ncontours,do_ncolours 
    write(9,*) xprop,yprop,propl_sz,propl_ang 
    write(9,*) nfrmt_func 
    !       legend parameters
    write(9,*) xcbar_min,ycbar_min,xcbar_max,ycbar_max 
    write(9,*) cbartl_x,cbarl_sz 
    write(9,*) nfrmt_cbar 
    write(9,*) xfbar_min,yfbar_min,xfbar_max,yfbar_max 
    write(9,*) fbartl_x,fbarl_sz 
    write(9,*) nfrmt_fbar 
    write(9,*) ncfill_tot 
    write(9,*) isort_n 
     
    close(9) 

end subroutine save_nprp_file_ascii                                                 
!----------------------------------------------------------------------
subroutine test_krig_npoints 
    use gb 
	implicit none

	integer :: k, npmin_old, npmax_old, npts_start, npts_end, nde
    logical :: right 
    real(dr) :: xm, ym 
	real :: val_norm
     
    if(ndata.lt.3) then 
        call range_error(  & 
        'Number of field data points must be ',  & 
        'greater than or equal to 3',' ') 
        return 
    endif 
     
    npmin_old=npmin 
    npmax_old=npmax 
     
     
    call krig_params 
    npts_start=npmin 
    npts_end=npmax 
    if(abort) return 
    open(9,file='krig.npoints.dat',status='unknown',form='formatted') 
    write(9,*) 'variables="npoints","nprop","norm","stderr"' 
     
    do
		call mouse_show_read(xm,ym,right,'nshow.mse') 
		if (right) exit
		
		call find_node(xm,ym,nde) 
		Write(9,*) 'zone t= "',nde,'"' 
     
		npmin=npts_start 
		npmax=npts_end 
     
		!     Krig value for chosen node
		do k=npts_end,npts_start,-5 
			npmin=k 
			npmax=k 
			call krig_point(x(nde),y(nde),nprop(nde),stderr(nde),drift(nde),  & 
			residual(nde)) 
			if(k.eq.npts_end) val_norm=nprop(nde) 
			write(9,*) real(k),nprop(nde),nprop(nde)-val_norm,stderr(nde) 
		end do 
     
    end do
     
    npmin=npmin_old 
    npmax=npmax_old 
    close(9) 

end subroutine test_krig_npoints                                                    
!----------------------------------------------------------------------
subroutine node_menu 
    use gb 
	implicit none

	integer :: iopt, inopt, my_IMenuTwo, ncf_calc
    logical :: same 

	character(15) :: option_list(17)
	option_list=(/	'Info',  & 
					'Move node',  & 
					'Optimize',  & 
					'Relax',  & 
					'--------------',  & 
					'Pick',  & 
					'Assign',  & 
					'Krige',  & 
					'Transform',  & 
					'Get nprop',  & 
					'Save nprop',  & 
					'-----------',  & 
					'Contour',  & 
					'Fill',  & 
					'Name',  & 
					'--------------',  & 
					'Xtras' & 
				/)

    same=.true. 
    do_nprps=.true. 
    do_pname=.true. 
    if(cint_n.lt.1.e-20) then 
        call set_cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_tot) 
    endif 
     
	iopt=1
	do
		call vmenu(option_list,17,nwx,nwy,'Nodes','node.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)        
			inopt=my_IMenuTwo('Mouse','Keyboard','Input how? ',1,1) 
			if(inopt.eq.1) then
				call show_node_mouse 
			else 
				call show_node_keyboard 
			endif 
		case (2) 
			call move_node 
			call do_screen_plot 
			saved=.false. 
		case (3) 
			call optimize_grid 
			if(do_node .or. do_ndnm) call do_screen_plot 
		case (4) 
			call relax_grid 
			call do_screen_plot 
		case (6) 
			call p_node_menu 
		case (7) 
			call assign_n_prop 
			same=.false. 
		case (8) 
			call krig_n_menu 
			same=.false. 
		case (9) 
			call transform_n_menu 
			same=.false. 
		case (10) 
			call check_save_nprop(same) 
			call read_nprp 
			if(abort) cycle 
			call do_screen_plot 
			same=.true. 
		case (11) 
			call save_nprp 
			same=.true. 
		case (13) 
			call cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_tot,do_ncontours,do_ncolours) 
			if(abort) cycle
			contours=.true. 
			fills=.false. 
			call do_screen_plot 
			same=.false. 
		case (14) 
			call fill_params(nprop,nn,ncf_calc,ncfill_tot,isort_n) 
			if(abort) cycle 
			fills=.true. 
			contours=.false. 
			call do_screen_plot 
			same=.false. 
		case (15) 
			call c_prop_form(nfrmt_np,cur_nprp_name) 
		case (17) 
			call node_xtras_menu(nwx,nwy) 
	    end select
	end do

    if(.not. same) call check_save_nprop(same) 
    do_nprps=.false. 
    do_pname=.false. 

end subroutine node_menu                                                            
!----------------------------------------------------------------------
subroutine node_xtras_menu(row,col) 
    use my_interacter 
    use gb 
    implicit none 

    integer :: iopt 
    integer :: row 
    integer :: col 
    character(40) :: option_list(18) 
    option_list=(/	'Draw flownet from 2 NPROP files',  & 
					'Save node connection info to CONNECT.LST',  & 
					'NPROP to GMS scalar .SCL',  & 
					'Pressure head from NPROP - Y coordinate',  & 
					'List NPROP if node chosen',  & 
					'Import GMS scalar as NPROP',  & 
					'Import raw ascii NPROP',  & 
					'Relax chosen nodes only',  & 
					'Overlay to TECPLOT from NPROP',  & 
					'Boundaries to TECPLOT from NPROP',  & 
					'Nprop vs npoints at a node',  & 
					'Nprop to TECPLOT file _.tec.dat',  & 
					'Set origin at xmin,ymin BEWARE !!!',  &
					!'Set NPROP to value from CSV file',  &
					'-----------',  & 
					!'OPENDX: create .dx surface file',  &
					'-----------',  & 
					'List XYZ if node chosen',  & 
					'Relax NPROP surface',  & 
					'Pond NPROP'  & 
				/) 
     
    iopt=1 
    do 
        call vmenu(option_list,18,col,row,'Miscellaneous node','nxtra.mnu',iopt) !fred help file out of date
        select case(iopt) 
        case (99) ! user escaped from menu
            exit 
        case (1) 
            call flonet_menu 
        case (2) 
            call save_conns 
        case (3) 
            call write_prop_2_gms 
        case (4) 
            call press_head 
        case (5) 
            call cnode_props 
        case (6) 
            call read_gms_scalar 
        case (7) 
            call read_raw_ascii_nprop 
        case (8) 
            call relax_ch_n 
            call do_screen_plot 
        case (9) 
            call nprop2ovr2tecplot 
        case (10) 
            call nprop2bnd2tecplot 
        case (11) 
            call test_krig_npoints 
        case (12) 
            call write_2D_mesh_to_tecplot 
        case (13) 
            call translate_grid_to_min 
        case (14) 
            !call Elevation_from_node_list
        case (15) 
            !call surface_to_opendx
        case (16) 
            call cnode_xyz 
        case (17) 
            call relax_surface 
        case (18) 
            call message(' Ponding NPROP...please wait ') 
            recalc_nicon_quad=.true. 
            call remove_plateaus 
            call find_sub_basins 
            call nodes_to_basins 
            call search_basin_exit_elev 
            call nprop_from_basin_exit_elev 
            call IWinClose(1) 
        end select 
    end do 

end subroutine node_xtras_menu                                                      
!----------------------------------------------------------------------
subroutine surface_to_opendx 
    use gb 
	implicit none

	integer :: i, j, l, len
  
    logical, allocatable :: use_n(:) ! use node
    logical, allocatable :: use_e(:) ! use element
    integer :: nn_u, ne_u 
    integer, allocatable :: trunc_index(:) ! truncated grid has new node numbers
    allocate(use_n(nn),use_e(ne),trunc_index(nn),stat=ialloc) 
    call check_alloc(ialloc,'Opendx mesh arrays') 
     
    use_e(:)=.false. 
    use_n(:)=.false. 
    do i=1,ne 
        if(check(node(in(i,1)),chosen) .and.  & 
        check(node(in(i,2)),chosen) .and.  & 
        check(node(in(i,3)),chosen)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            use_e(i)=.true. 
        end if 
        if(use_e(i)) then 
            do j=1,3 
                use_n(in(i,j))=.true. 
            end do 
        end if 
    end do 
     
    ne_u=0 ! count elements used
    do i=1,ne 
        if(use_e(i)) ne_u=ne_u+1 
    end do 
     
    nn_u=0 ! count nodes used
    do i=1,nn 
        if(use_n(i)) then 
            nn_u=nn_u+1 
            ! old node i is now node nn_u
            trunc_index(i)=nn_u 
        end if 
    end do 
     
    len=iactuallength(cur_nprp_name) 
    ofile=cur_prefix(:flen)//'.'//cur_nprp_name(:len)//'.dx' 
    open(98,file=ofile,form='formatted') 
     
    WRITE(98,*)'object 1 class array type float rank 1 shape 3 items ',nn_u,' data follows' 
    do j=1,nn 
        if(use_n(j)) write(98,*) x(j)+295000.,y(j)+5570000.,nprop(j)  
        60			 	format(3g20.8) 
    end do 
     
    WRITE(98,*)'object 2 class array type int rank 1 shape 3 items ',ne_u,' data follows' 
    do l=1,ne 
        if(use_e(l)) then 
            write(98,40) ((trunc_index(in(l,j))-1),j=1,3) 
            40			 format(3i10) 
        end if 
    end do 
     
    write(98,*) 'attribute "element type" string "triangles"' 
    write(98,*) 'attribute "ref" string "positions"' 
     
    write(98,*) 'object "irregular positions irregular connections" class field' 
    write(98,*) 'component "positions" value 1' 
    write(98,*) 'component "connections" value 2' 
     
     
    close(98) 
     
    deallocate(use_n,use_e,trunc_index) 
    return 
end subroutine surface_to_opendx                                                    
!----------------------------------------------------------------------
subroutine Elevation_from_node_list 
    use gb 
	implicit none

    integer :: nodeid
    integer :: nfil, ifil, ifil_old
	
	real :: BEDelevation
	character(80)       :: csv_file(maxfil) 
    character*80 line
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,'*.csv',csv_file,nfil) !fred .scl assumed gms scalar extension
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No CSV files exist',' ') 
        abort=.true. 
        return 
    endif 
     
	ifil_old=ifil
	call scrl_menu(csv_file,nfil,nwx,nwy,'Node elevation files ','csv.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		ofile=csv_file(ifil) 
     
     
		call message(' Reading '//ofile//'...Please wait ') 
		open(98,file=ofile,form='formatted') 
		read(98,'(a)') line 
     
		read_river: do 
			read(98,*,iostat=status) nodeID,BEDelevation 
			if(status /= 0) exit read_river 
         
			if(nodeID >0) nprop(nodeID)=BEDelevation 
         
		end do read_river 
     
	end select

end subroutine Elevation_from_node_list                                             
!----------------------------------------------------------------------
subroutine translate_grid_to_min 
    use gb 
	implicit none

	integer :: i

    do i=1,nn 
        x(i)=x(i)-xmin 
        y(i)=y(i)-ymin 
    end do 
    call plot_defaults 
    call do_screen_plot 

end subroutine translate_grid_to_min                                                
!----------------------------------------------------------------------
subroutine nprop2bnd2tecplot 
    use gb 
	implicit none

	integer :: i, k, jj, n1, ii
    real(dr) xt(nb_cur),yt(nb_cur),zt(nb_cur) 
     
    ofile=cur_prefix(:flen)//'.bnd.tec_geometry.dat' 
    open(98,file=ofile,status='unknown',form='formatted') 
     
    jj=0 
    area_loop: do i=1,area 
        jj=0 
        bnd_loop: do k=0,nbn(i) ! boundary node loop
            n1=bn(i,k) 
            jj=jj+1 
            xt(jj)=x(n1) 
            yt(jj)=y(n1) 
            zt(jj)=nprop(n1) 
        end do bnd_loop 
         
        write(98,*) 'GEOMETRY T=LINE3D' 
        WRITE(98,*) '1' 
        write(98,*) jj 
        do ii=1,jj 
            write(98,*) xt(ii),yt(ii),zt(ii) 
        end do 
    end do area_loop 
     
    close(98) 

end subroutine nprop2bnd2tecplot                                                    
!----------------------------------------------------------------------
subroutine nprop2ovr2tecplot 
    use gb 
	implicit none

	integer :: i, l, len, jj, i1, i2, i3, nde, ii
	logical :: write_geom
    real(dr) :: zp 
    real(dr) :: xt(10000),yt(10000),zt(10000) 
     
    ! use current overlay
    call read_overlay 
    if(novr.gt.0) then 
        write_geom=.false. 
        len=iactuallength(cur_ovr_file) 
        ofile=cur_ovr_file(:len)//'.tec_geometry.dat' 
        open(98,file=ofile,status='unknown',form='formatted') 
         
        jj=0 
        overlay_loop: do i=2,nnovr 
            if(abs(xo(i)-xo(1)).gt.1.e-5) then ! valid utm so add if OK
                call find_element(xo(i),yo(i),l) ! find element containing xp, yp
                if(l.gt.0) then ! valid point
                    i1=in(l,1) 
                    i2=in(l,2) 
                    i3=in(l,3) 
                    call tri_interp(x(i1),y(i1),nprop(i1),  & 
                    x(i2),y(i2),nprop(i2),  & 
                    x(i3),y(i3),nprop(i3),  & 
                    xo(i),yo(i),zp) 
                else 
                    call find_node(xo(i),yo(i),nde) 
                    zp=nprop(nde) 
                endif 
                jj=jj+1 
                xt(jj)=xo(i) 
                yt(jj)=yo(i) 
                zt(jj)=zp 
!                    write(99,*) jj,xt(jj),yt(jj),zt(jj) 
                cycle overlay_loop 
            else ! end of polyline ie. -999. -999.
                if(jj.gt.0) write_geom=.true. 
!				write(99,*) 'done piece of ovr'
            endif 
             
            if(write_geom) then 
                write(98,*) 'GEOMETRY T=LINE3D' 
                WRITE(98,*) '1' 
                write(98,*) jj 
                do ii=1,jj 
                    write(98,*) xt(ii),yt(ii),zt(ii) 
                end do 
                jj=0 
                write_geom=.false. 
            endif 
             
        end do overlay_loop 
         
    endif 
    close(98) 

end subroutine nprop2ovr2tecplot                                                    
!----------------------------------------------------------------------
subroutine tri_interp(x1,y1,p1,x2,y2,p2,x3,y3,p3,xint,yint,pint) 
	use machine_constants
	implicit none

    real(dr) :: x1,y1,x2,y2,x3,y3,xint,yint,pint,area, w1, w2, w3 
    real :: p1,p2,p3 

    area=((y2-y3)*x1+(y3-y1)*x2+(y1-y2)*x3)/2. 
    w1=((x2*y3-x3*y2)+(y2-y3)*xint+(x3-x2)*yint)/(2.*area) 
    w2=((x3*y1-x1*y3)+(y3-y1)*xint+(x1-x3)*yint)/(2.*area) 
    w3=((x1*y2-x2*y1)+(y1-y2)*xint+(x2-x1)*yint)/(2.*area) 
    pint=w1*p1+w2*p2+w3*p3 

end subroutine tri_interp                                                           
!----------------------------------------------------------------------
subroutine tog_n_bseg 
    use gb 
	implicit none

	integer :: i, narea, istrt, iend

	allocate(lbn(0:max(nb_cur,no_cur)),stat=ialloc) 
    call check_alloc(ialloc,'tog_n_bseg lbn') 
     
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
     
     
    !     Toggle the appropriate nodes
    i=istrt 
    do 
		nd=lbn(i) 
		call n_toggle(nd) 
		if(check(node(nd),chosen)) then 
			call draw_node(nd,yellow,sn_sz) 
		else 
			call draw_node(nd,ncol_nd,sn_sz) 
		endif 
		i=i+1 
		if(i.gt.lnbn) i=1 
		if(i == iend) exit 
	end do
	call n_toggle(lbn(iend)) 
    if(check(node(lbn(iend)),chosen)) then 
        call draw_node(lbn(iend),yellow,sn_sz) 
    else 
        call draw_node(lbn(iend),ncol_nd,sn_sz) 
    endif 
     
    deallocate(lbn) 

end subroutine tog_n_bseg                                                           
!----------------------------------------------------------------------
subroutine krig_n_menu 
    use gb 
	implicit none

	integer :: inopt, my_IMenuTwo, i
    character(50) :: otitle, dtitle 
    logical :: same 

	integer :: iopt
	character(16) :: option_list(6)
	option_list=(/	'Field data', &
					'Go', &
					'Result', &
					'Error', &
					'Drift',  & 
					'Keep error/drift' &
				/) 
    
	iopt=1
	do
		call vmenu(option_list,6,nwx,nwy,'Krige nodes','krig.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)        
			call field_menu 
		case (2)  
			call krig_n_chosen 
			same=.false. 
		case (3)
			plt_stderr=.false. 
			plt_drift=.false. 
			call temp_title(2,'Kriged nodal function',otitle) 
			call cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_tot,do_ncontours,do_ncolours) 
			if(abort) cycle 
			call do_screen_plot 
			call temp_title(2,otitle,dtitle) 
		case (4) 
			call temp_title(2,'Standard error of estimates',otitle) 
			plt_stderr=.true. 
			call cont_params(stderr,nn,cmin_s,cmax_s,cint_s,ncol_tot,do_ncontours,do_ncolours) 
			if(abort) cycle 
			call do_screen_plot 
			call temp_title(2,otitle,dtitle) 
		case (5)
			if(.not. do_drift) cycle
			call temp_title(2,'Kriged drift',otitle) 
			plt_drift=.true. 
			call cont_params(drift,nn,cmin_d,cmax_d,cint_d,ncol_tot,do_ncontours,do_ncolours) 
			if(abort) cycle
			call do_screen_plot 
			call temp_title(2,otitle,dtitle) 
		case (6) 
			if(yesno('Overwrite result? ',2)) then 
				inopt=my_IMenuTwo('Error','Drift','Keep what? ',1,1) 
				if(inopt.eq.1) then 
					do i=1,nn 
						nprop(i)=stderr(i) 
					enddo 
				else 
					if(do_drift) then 
						do i=1,nn 
							nprop(i)=drift(i) 
						enddo 
					else 
						call range_error(' ',  & 
						'No drift calculated',' ') 
					endif 
				endif 
			endif 
		end select
	end do

    plt_stderr=.false. 
    plt_drift=.false. 

end subroutine krig_n_menu                                                          
!----------------------------------------------------------------------
subroutine check_save_nprop(same) 
    use gb 
	implicit none

    logical same 
    if(.not. same) then 
        if(yesno(' Save changes to node property file? ',1)) then 
            call save_nprp 
        endif 
    endif 

end subroutine check_save_nprop                                                     
!----------------------------------------------------------------------
subroutine transform_n_menu 
    use gb 
	implicit none

	integer :: i, ival, my_IMenuTwo
	real :: constant

    character*50 o_pname 
    real old_nprop(nn) ! fred

	integer :: iopt
	character(11) :: option_list(11)
	option_list=(/	'Add', &
					'Subtract', & 
					'Multiply', &
					'Divide', &
					'Maximum',  & 
					'Minimum', &
					'Absolute', &
					'Log', &
					'Anti-Log', &
					'Ln', &
					'Anti-Ln' &
				/) 
    
    constant=1.0 

	iopt=1
	do
		call vmenu(option_list,11,nwx,nwy,'Transform NPROP','ntrnsfrm.mnu',iopt) !fred help file out of date

		if(iopt == 99) exit  ! user escaped from menu

		if(iopt.lt.7) then 
			ival=my_IMenuTwo('File','Constant','Choose operator? ',1,1) 
			if(ival.eq.1) then 
				do i=1,nn 
					old_nprop(i)=nprop(i) 
				end do 
				o_pname=cur_nprp_name 
				call read_nprp 
				if(abort) cycle
				cur_nprp_name=o_pname 
			else 
				call get_value('Constant? ',constant,frmt(nfrmt_np)) 
			endif 
		endif 

		select case(iopt)
		case (1)
			if(ival.eq.1) then 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=old_nprop(i)+nprop(i) 
				end do 
			else 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=nprop(i)+constant 
				end do 
			endif 
		case (2)  
			if(ival.eq.1) then 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=old_nprop(i)-nprop(i) 
				end do 
			else 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=nprop(i)-constant 
				end do 
			endif 
		case (3)  
			if(ival.eq.1) then 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=old_nprop(i)*nprop(i) 
				end do 
			else 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=nprop(i)*constant 
				end do 
			endif 
		case (4)  
			if(ival.eq.1) then 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=old_nprop(i)/nprop(i) 
				end do 
			else 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=nprop(i)/constant 
				end do 
			endif 
		case (5)  
			if(ival.eq.1) then 
				do i=1,nn 
					if(check(node(i),chosen))  & 
					nprop(i)=max(old_nprop(i),nprop(i)) 
				end do 
			else 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=max(nprop(i),constant) 
				end do 
			endif 
		case (6)  
			if(ival.eq.1) then 
				do i=1,nn 
					if(check(node(i),chosen))  & 
					nprop(i)=min(old_nprop(i),nprop(i)) 
				end do 
			else 
				do i=1,nn 
					if(check(node(i),chosen)) nprop(i)=min(nprop(i),constant) 
				end do 
			endif 
		case (7)  
			do i=1,nn 
				nprop(i)=abs(nprop(i)) 
			end do 
		case (8)  
			do i=1,nn 
				if(nprop(i).gt.0.) then 
					nprop(i)=log10(nprop(i)) 
				else 
					nprop(i)=0.0 
				endif 
			end do 
		case (9)  
			do i=1,nn 
				nprop(i)=10**(nprop(i)) 
			end do 
		case (10)  
			do i=1,nn 
				if(nprop(i).gt.0.) then 
					nprop(i)=log(nprop(i)) 
				else 
					nprop(i)=0.0 
				endif 
			end do 
		case (11)  
			do i=1,nn 
				nprop(i)=exp(nprop(i)) 
			end do 
		end select
	end do

end subroutine transform_n_menu                                                     
!----------------------------------------------------------------------
subroutine flonet_menu 
    use gb 
	implicit none

	integer :: i, ndum

	integer :: iopt
	character(11) :: option_list(3)
	option_list=(/	'Get', &
					'Modify', &
					'Move titles' &
				/) 

	iopt=1
	do
		call vmenu(option_list,3,nwx,nwy,'Flonet data','flonet.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call read_nprp 
			if(abort) cycle
			cur_first_name=cur_nprp_name 
			do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
				first(i)=nprop(i) 
			end do 
			hmin=cmin_n 
			hmax=cmax_n 
			hint=cint_n 
			ndum=0 
			call cont_params(first,nn,hmin,hmax,hint,ndum,do_ncontours,do_ncolours) 
			if(abort) cycle 

			call read_nprp 
			if(abort) cycle 
			cur_second_name=cur_nprp_name 
			do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
				stream(i)=nprop(i) 
			end do 
			smin=cmin_n 
			smax=cmax_n 
			sint=cint_n 
			ndum=0 
			call cont_params(stream,nn,smin,smax,sint,ndum,do_ncontours,do_ncolours) 
			if(abort) cycle 
			do_flonet=.true. 
			call do_screen_plot 
		case(2)  
			call cont_params(first,nn,hmin,hmax,hint,ndum,do_ncontours,do_ncolours) 
			if(abort) cycle
			call cont_params(stream,nn,smin,smax,sint,ndum,do_ncontours,do_ncolours) 
			if(abort) cycle
			call do_screen_plot 
		case (3) 
			call move_net_menu 
		end select
	end do

    do_flonet=.false. 

end subroutine flonet_menu                                                          
!----------------------------------------------------------------------
subroutine p_node_menu 
    use gb 
	implicit none

    character(50) :: otitle, dtitle 

	integer :: iopt
	character(17) :: option_list(22)
	option_list=(/	'Flip',  & 
					'Off',  & 
					'Node',  & 
					'Rectangle',  & 
					'Polygon',  & 
					'Circle',  & 
					'Area',  & 
					'Boundary',  & 
					'Value',  & 
					'Line',  & 
					'File list',  & 
					'Within .OVR', &
					'Within .GEN', &
					'Closest.OVR', &
					'Within raster', &
					'Expand chosen',  & 
					'---------',  & 
					'Get chosen',  & 
					'Save chosen',  & 
					'Totals',  & 
					'List chosen',  & 
					'Get chosen ascii'  & 
				/) 
    !
    do_chosen=.true. 
    do_nodes=.true. 
    do_segs=.false. 
    call temp_title(2,'Chosen nodes',otitle) 
    call do_screen_plot 
    
	iopt=1
	do
		call vmenu(option_list,22,nwx,nwy,'Pick node','npick.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call tog_n_flip 
		case (2) 
			call tog_n_clr 
		case (3) 
			call tog_n 
		case (4) 
			call tog_n_rect 
		case (5) 
			call tog_n_poly 
		case (6) 
			call tog_n_circ 
		case (7) 
			call tog_n_area 
		case (8) 
			call tog_n_bseg 
		case (9) 
			call tog_n_by_value 
		case (10) 
			call tog_n_line 
		case (11) 
			call tog_n_list_file 
		case (12) 
			call tog_n_within_ovr
		case (13) 
			call read_gendat_for_size 
			if(abort) cycle
			call tog_n_within_gen
		case (14) 
			call tog_n_closest_to_ovr
		case (15) 
			call tog_n_within_raster
		case (16) 
			call expand_n_chosen
			call do_screen_plot
		case (18) 
			call read_n_chosen 
		case (19) 
			call save_n_chosen 
		case (20) 
			call p_n_summary 
		case (21) 
			call list_n_chosen
		case (22) 
			call read_n_chosen_ascii 
		end select 
	end do

    do_chosen=.false. 
    call temp_title(2,otitle,dtitle) 

end subroutine p_node_menu                                                          
!----------------------------------------------------------------------
subroutine list_n_chosen 
    use gb 
	implicit none

	integer :: i, len

    character(80) :: nlist_file 
     
    abort=.false. 
    

	do 
		call get_pname('Chosen node list file prefix ',nlist_file) 
		if(abort) return 
     
		len=IActualLength(nlist_file) 
		ofile=nlist_file(:len)//'.nlist' 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	end do
   
    CALL message(' Saving '//nlist_file) 
    open(9,file=ofile,status='unknown',form='formatted') 
    do i=1,nn 
        if(check(node(i),chosen)) then 
            write(9,*) i 
        endif 
    end do 
    close(9) 

end subroutine list_n_chosen                                                    
!----------------------------------------------------------------------
subroutine set_bnode_types 
    use gb 
	implicit none

	integer :: i, j, k

    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        call set(node(i),b_2nd_type) 
        bc_2(i)=0.0 
    end do 
    !
    do  j=1,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        i=obn(j) 
        call set(node(i),out_bndy) 
        call set(node(i),any_bndy) 
    end do 
    !
    do  k=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
        do  j=1,nbn(k)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
            i=bn(k,j) 
            if(hole(k)) then 
                call set(node(i),out_bndy) 
            endif 
            call set(node(i),any_bndy) 
        end do 
    end do 

end subroutine set_bnode_types                                                      
!----------------------------------------------------------------------
subroutine assign_n_prop 
    use gb 
	implicit none

	integer :: i, ncol_total
	real :: value

    character*28 prompt 
    
    value=nprop(1) 
    prompt='Value to be assigned: ' 
    call get_value(prompt,value,frmt(nfrmt_np)) 
    if(abort) return 
    
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),chosen)) nprop(i)=value 
    end do 
     
    if(cint_n.lt.1.e-20) then 
        call set_cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_total) 
    endif 

end subroutine assign_n_prop                                                        
!----------------------------------------------------------------------
subroutine tog_n_by_value 
    use gb 
	implicit none

	integer :: i
	real :: const
    character(28) :: prompt 

	integer :: iopt
	character(22) :: option_list(3)
	option_list=(/	'Greater than constant', &
					'Less than constant',  & 
					'Equal to constant' &
				/) 

    const=nprop(1) 
    prompt='Constant to use for test: ' 
    call get_value(prompt,const,frmt(nfrmt_np)) 
    if(abort) return 
     
	iopt=1
	do
		call vmenu(option_list,3,nwx,nwy,'Toggle nodes if value is ','tog_val.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
				if(nprop(i).gt.const) call n_toggle(i) 
			end do 
		case (2) 
		    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
				if(nprop(i).lt.const) call n_toggle(i) 
			end do 
		case (3)
			do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
				if(nprop(i).eq.const) call n_toggle(i) 
			end do 
		end select
	end do
    
end subroutine tog_n_by_value                                                       
!----------------------------------------------------------------------
subroutine krig_n_chosen 
    use gb 
	implicit none

	integer :: k, num, ntim, ncol_total
    real :: time_begin, time_end 
    !
    if(ndata.lt.3) then 
        call range_error(  & 
        'Number of field data points must be ',  & 
        'greater than or equal to 3',' ') 
        return 
    endif 
    !
    call krig_params 
    if(abort) return 
    call count_n_chosen(num) 
	if(num < nn) then
	    call warn_wait('Warning: Currently, not all nodes are chosen') 
	endif

     
    call cpu_time(time_begin) 
     
    !
    !     Krig value for chosen nodes
    call gb_message('Kriging chosen nodes...') 
    do  k=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(check(node(k),chosen)) then 
            call krig_point(x(k),y(k),nprop(k),stderr(k),drift(k),  & 
            residual(k)) 
            num=num-1 
        endif 
        call gb_progress(int(real(k)/real(nn)*100)) 
    end do 
    call cpu_time(time_end) 
    ntim=nint(time_end-time_begin) 
    call IWinOutStringXY(1,1,'Time to Krig chosen nodes (seconds): ') 
    call IWinOutIntegerXY(40,1,ntim,10) 
    call key_pause 
     
	call gb_message_close

    if(cint_n.lt.1.e-20) then 
        call set_cont_params(nprop,nn,cmin_n,cmax_n,cint_n,ncol_total) 
    endif 

end subroutine krig_n_chosen                                                        
!----------------------------------------------------------------------
subroutine n_toggle(i) 
    use gb 
	implicit none

	integer :: i

    select case (pick_mode) 
    case(toggle_it) 
        call toggle(node(i),chosen) 
         
    case(turn_it_off) 
        call clear(node(i),chosen) 
         
    case(turn_it_on) 
        call set(node(i),chosen) 
    end select 
     
    if(check(node(i),chosen)) then 
        call draw_node(i,yellow,sn_sz) 
    else 
        call draw_node(i,ncol_nd,sn_sz) 
    endif 
     
end subroutine n_toggle                                                             
!----------------------------------------------------------------------
subroutine tog_n_all 
    use gb 
	implicit none

	integer :: i

    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        call n_toggle(i) 
    end do 

end subroutine tog_n_all                                                            
!----------------------------------------------------------------------
subroutine tog_n_poly 
    use gb 
	implicit none
	     
    integer :: i, j, npoly 
    logical :: in_poly 
    logical :: right 
    real(dr) :: bxr(1000),byr(1000) 
    real(dr) :: test 

	test=(gxmax-gxmin)/100.0 

	do
		npoly=0
		
		! get start point
		call mouse_show_read(bxr(1),byr(1),right,'npoly.mse') 
		if(right) return

		i=2
		do
			call rubber_line(bxr(i-1),byr(i-1),bxr(i),byr(i),right,'npoly.mse') 
			call IGrPlotMode('E') 
			! Plot result from rubber line
			call IGrMoveTo(sngl(bxr(i-1)),sngl(byr(i-1))) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(bxr(i)),sngl(byr(i))) 
			if(right) then 
				do  j=1,i-1	! Clear the polyline from the screen                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
					call IGrMoveTo(sngl(bxr(j)),sngl(byr(j))) 
					call IMouseCursorHide 
					call IGrLineTo(sngl(bxr(j+1)),sngl(byr(j+1))) 
					call IGrPoint(sngl(bxr(j)),sngl(byr(j))) 
				end do 
				call IGrPlotMode('N') 
				return
			else
				if(abs(bxr(i)-bxr(1)) < test .and. abs(byr(i)-byr(1)) < test) then  ! close to start point
					exit
				endif
				npoly=i
			endif 
			i=i+1
		end do

		npoly=npoly+1
        
		if(npoly > 2) then
			! Clear the polygon from the screen
			do  i=1,npoly-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
				call IGrMoveTo(sngl(bxr(i)),sngl(byr(i))) 
				call IMouseCursorHide 
				call IGrLineTo(sngl(bxr(i+1)),sngl(byr(i+1))) 
				call IGrPoint(sngl(bxr(i)),sngl(byr(i))) 
			end do 

			bxr(npoly)=bxr(1)
			byr(npoly)=byr(1)

			call IGrPlotMode('N') 
			do  i=1,nn                         
				if(in_poly(npoly,bxr,byr,x(i),y(i))) then
					call n_toggle(i) 
				endif 
			end do 
		endif
		call IGrPlotMode('N') 

	end do

end subroutine tog_n_poly                                                           
!----------------------------------------------------------------------
subroutine tog_n 
    use gb 
	implicit none

	integer :: i

    do
		call pick_node(i) 
		if(abort) return
		 
        if (i.gt.0) then 
            call n_toggle(i) 
        endif 

	end do

end subroutine tog_n                                                                
!----------------------------------------------------------------------
subroutine tog_n_circ 
    use gb 
	implicit none

    integer :: i
	logical :: right 
	real :: r
    real(dr) :: xm, ym, xm2, ym2, xc, yc, dist 

    do
		call rubber_circle(xm,ym,xm2,ym2,r,right,'ncirc.mse') 
		if(right) return 

        do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            xc=x(i) 
            yc=y(i) 
            if(plan_view)then 
                dist=sqrt((xm-xc)**2+(ym-yc)**2) 
            else 
                dist=sqrt((xm-xc)**2+((ym-yc)*xy_ratio)**2) 
            endif 
            if (dist.LT.r) then 
                call n_toggle(i) 
            endif 
        end do 

	end do

end subroutine tog_n_circ                                                           
!----------------------------------------------------------------------
subroutine tog_n_rect 
    use gb 
	implicit none

    integer :: i, j, p, n 
    real :: bxr(5), byr(5), f 
    logical :: right 
    real(dr) :: xm, ym, xm2, ym2, xc, yc 
    
    do 
		call rubber_box(xm,ym,xm2,ym2,right,'nrect.mse') 
		if(right) exit 
    
		bxr(1)=xm 
		byr(1)=ym 
		bxr(2)=xm 
		byr(2)=ym2 
		bxr(3)=xm2 
		byr(3)=ym2 
		bxr(4)=xm2 
		byr(4)=ym 
		bxr(5)=xm 
		byr(5)=ym 
		do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			xc=x(i) 
			yc=y(i) 
			p=0 
			n=0 
			do  j=1,4                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
				f=(yc-byr(j))*(bxr(j+1)-bxr(j))  & 
				-(xc-bxr(j))*(byr(j+1)-byr(j)) 
				if (f.lt.0.0) then 
					p=p+1 
				else 
					n=n+1 
				endif 
			end do 
			if (p.eq.0) then 
				call n_toggle(i) 
			endif 
		end do 
	end do

end subroutine tog_n_rect                                                           
!----------------------------------------------------------------------
subroutine tog_n_area 
    use gb 
	implicit none

    integer :: i, j, k, l, in_area
	logical :: ndone(nn)  ! fred
    logical :: right 
    real(dr) :: xm,ym 

    call mouse_show_read(xm,ym,right,'mkhole.mse') 
    if (right) return

	do l=1,area 
		if(in_area(l,xm,ym)) then 
			if(have_grid) then
				ndone(:)=.false. 
				do i=1,ne 
					if (el_area(i).eq. l) then 
						do j=1,3 
							if(.not.ndone(in(i,j))) then 
								k=in(i,j) 
								call n_toggle(k) 
								ndone(in(i,j))=.true. 
							endif 
						end do 
					endif 
				end do 
			else
				do i=1,nbn(l)
					call n_toggle(bn(l,i))
				end do
			endif
			exit 
		end if 
	end do
     
end subroutine tog_n_area                                                           
!----------------------------------------------------------------------
subroutine choose_pick_mode 
    use gb 
	implicit none

    character*10 types(3) 
    data types/'Toggle','Off','On'/ 
     
    call menu_laf 
    pick_mode=IMenuVertic(types,3,itoolx,itooly,'Mode? ',0,2,1) 

end subroutine choose_pick_mode                                                     
!----------------------------------------------------------------------
subroutine tog_n_flip 
    use gb 
	implicit none

	integer :: i

	do i=1,nn
		call toggle(node(i),chosen) 
        if(check(node(i),chosen)) then 
            call draw_node(i,yellow,sn_sz) 
        else 
            call draw_node(i,ncol_nd,sn_sz) 
        endif 
	end do

end subroutine tog_n_flip                                                            
!----------------------------------------------------------------------
subroutine tog_n_clr 
    use gb 
	implicit none

	integer :: i

    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        call clear(node(i),chosen) 
        call draw_node(i,ncol_nd,sn_sz) 
    end do 

end subroutine tog_n_clr                                                            
!----------------------------------------------------------------------
subroutine tog_n_clr_hidden 
    use gb 
	implicit none

	integer :: i

    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        call clear(node(i),chosen) 
    end do 

end subroutine tog_n_clr_hidden                                                     
!----------------------------------------------------------------------
subroutine show_n_chosen 
    use gb 
	implicit none

	integer :: i

    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),chosen)) then 
            call draw_node(i,yellow,sn_sz) 
        else 
            call draw_node(i,ncol_nd,sn_sz) 
        endif 
    end do 

end subroutine show_n_chosen                                                        
!----------------------------------------------------------------------
subroutine count_n_chosen(num) 
    use gb 
	implicit none

	integer :: i, num

    num=0 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),chosen)) then 
            num=num+1 
        endif 
    end do 

end subroutine count_n_chosen                                                       
!----------------------------------------------------------------------
subroutine draw_node(i,ncol,size) 
    use gb 
	implicit none

	integer :: i, ncol
	real :: sunit, size

    call IGrFillPattern(4,0,0) 
    sunit=(gxmax-gxmin)/100.0 
    call IGrColourN(ncol) 
    call IMouseCursorHide 
    call IGrCircle(sngl(x(i)),sngl(y(i)),sunit*size) 
    call IMouseCursorShow 

end subroutine draw_node                                                            
!----------------------------------------------------------------------
subroutine plot_nodes 
    use gb 
	implicit none

	integer :: i

    call IGrCharSize(0.3,0.3) 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        call draw_node(i,ncol_nd,sn_sz) 
    end do 

end subroutine plot_nodes                                                           
!----------------------------------------------------------------------
subroutine plot_ndnm 
    use gb 
	implicit none

	integer :: i, nstrt
    character(6) :: nnode 

    call igrcolourn(ncol_ndnm) 
    call igrcharjustify('c') 
    call igrcharsize(cx*propl_sz,cy*propl_sz) 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        call integertostring(i,nnode,'(i6)') 
        nstrt=ilocatechar(nnode) 
        call igrcharout(sngl(x(i)),sngl(y(i)),nnode(nstrt:)) 
    end do 

end subroutine plot_ndnm                                                            
!----------------------------------------------------------------------
subroutine move_node 
    use gb 
	implicit none

    integer :: nde
    logical :: right 
    real(dr) :: xm,ym,xm2,ym2
    
	do
		call mouse_show_read(xm,ym,right,'nmove.mse') 
		if (right) exit 
		
		call IGrCharSize(.4,.4) 
		call find_node(xm,ym,nde) 
		xm=x(nde) 
		ym=y(nde) 
		call IWinOpen(nwx,nwy,20,2) 
		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if(right) then 
			call xy_input(xm,ym) 
			xm2=xm 
			ym2=ym 
		endif 
		call IMouseCursorHide 
		call IGrMoveTo(sngl(x(nde)),sngl(y(nde))) 
		call IGrLineTo(sngl(xm2),sngl(ym2)) 
		x(nde)=xm2 
		y(nde)=ym2 
    end do

end subroutine move_node                                                            
!----------------------------------------------------------------------
subroutine find_node(x1,y1,p_node) 
    use gb 
	implicit none

    integer :: i, p_node 
    real(dr) :: x1, y1, dist_min, f1 

    dist_min=1.0e20 
    do i=1,nn 
		if(plan_view)then 
			f1=sqrt((x1-x(i))**2+((y1-y(i)))**2) 
		else 
			f1=sqrt((x1-x(i))**2+((y1-y(i))*xy_ratio)**2) 
		endif 
		if(f1.lt.dist_min) then 
			p_node=i 
			dist_min=f1 
		endif 
	end do

end subroutine find_node                                                            
!----------------------------------------------------------------------
subroutine pick_node(p_node) 
    use gb 
	implicit none

    integer :: p_node 
    logical :: right 
    real(dr) :: xm, ym
    !
    abort=.false. 
    call mouse_show_read(xm,ym,right,'npick.mse') 
    if(right) then 
        abort=.true. 
        return 
    endif 
    
	call find_node(xm,ym,p_node)

end subroutine pick_node                                                            
!----------------------------------------------------------------------
subroutine show_node_mouse 
    use gb 
	implicit none

	integer :: nde
    logical :: right 
    real(dr) :: xm, ym 
     
    call InPopup('ON') 
    call IGrCharSize(.4,.4) 
    do
		call mouse_show_read(xm,ym,right,'nshow.mse') 
		if (right) exit 
		
		call find_node(xm,ym,nde) 
		call draw_node(nde,yellow,sn_sz) 
		call mess_laf 
		call IWinOpen(999,1,34,8) 
		call IWinOutStringXY(2,1,'NODE:') 
		call IWinOutIntegerXY(8,1,nde,8) 
		call IWinOutStringXY(2,2,'X coord:') 
		call IWinOutDoubleXY(12,2,x(nde),frmt(nfrmt_gen)) 
		call IWinOutStringXY(2,3,'Y coord:') 
		call IWinOutDoubleXY(12,3,y(nde),frmt(nfrmt_gen)) 
		call IWinOutStringXY(2,4,'Property: ') 
		if(allocated(nprop)) then 
			call IWinOutStringXY(2,4,'Property: ') 
			call IWinOutRealXY(12,4,nprop(nde),frmt(nfrmt_np)) 
		endif 
     
		if(check(node(nde),any_bndy)) then 
			call IWinOutStringXY(2,6,'Boundary node ') 
		else 
			call IWinOutStringXY(2,6,'                 ') 
		endif 
     
		call IWinOutCentre(8,'Press any key to continue') 
		call key_pause 
		call IGrPlotMode('N') 
		call IWinClose(1) 
	end do

end subroutine show_node_mouse                                                      
!----------------------------------------------------------------------
subroutine show_area_mouse 
    use gb 
	implicit none

    integer :: i, in_area
	logical :: right 
    real(dr) :: xm, ym 
     
    call InPopup('ON') 
    call IGrCharSize(.4,.4) 
    
	do
		call mouse_show_read(xm,ym,right,'nshow.mse') 
		if (right) exit
     
		do i=1,area 
			if(in_area(i,xm,ym)) then 
				call mess_laf 
				call IWinOpen(999,1,44,8) 
				call IWinOutStringXY(2,1,'AREA:') 
				call IWinOutIntegerXY(8,1,i,8) 
				call IWinOutStringXY(2,2,'Target length:') 
				call IWinOutRealXY(16,2,elength(i),frmt(nfrmt_gen)) 
				call IWinOutStringXY(2,3,'Stretch factor:') 
				call IWinOutRealXY(16,3,stretch_factor(i),frmt(nfrmt_gen)) 
				call IWinOutStringXY(2,4,'Node drop rate:') 
				call IWinOutIntegerXY(16,4,ndrop_rate(i),5) 
				call IWinOutCentre(8,'Press any key to continue') 
				call key_pause 
				call IGrPlotMode('N') 
				call IWinClose(1) 
				exit 
			end if 
		end do 
	end do

end subroutine show_area_mouse                                                      
!----------------------------------------------------------------------
subroutine show_node_keyboard 
    use gb 
	implicit none

    save nde 

	integer :: nde
    
    call InPopup('ON') 
    call IGrCharSize(.4,.4) 

    do
		call nd_input(nde) 
		if(abort) exit 
		call draw_node(nde,yellow,sn_sz) 
		call mess_laf 
		call IWinOpen(999,1,34,8) 
		call IWinOutStringXY(2,1,'NODE:') 
		call IWinOutIntegerXY(8,1,nde,8) 
		call IWinOutStringXY(2,2,'X coord:') 
		call IWinOutDoubleXY(12,2,x(nde),frmt(nfrmt_gen)) 
		call IWinOutStringXY(2,3,'Y coord:') 
		call IWinOutDoubleXY(12,3,y(nde),frmt(nfrmt_gen)) 
		if(allocated(nprop)) then 
			call IWinOutStringXY(2,4,'Property: ') 
			call IWinOutRealXY(12,4,nprop(nde),frmt(nfrmt_np)) 
		endif 
     
		if(check(node(nde),any_bndy)) then 
			call IWinOutStringXY(2,6,'Boundary node ') 
		else 
			call IWinOutStringXY(2,6,'                 ') 
		endif 
     
		call IWinOutCentre(8,'Press any key to continue') 
		call key_pause 
		call IGrPlotMode('N') 
		call IWinClose(1) 
	end do

end subroutine show_node_keyboard                                                   
!----------------------------------------------------------------------
subroutine show_area_keyboard 
    use gb 
	implicit none

    save na 

	integer :: i, na
	real(dr) :: xc, yc
    
    call InPopup('ON') 
    call IGrCharSize(.4,.4) 

    do
		call area_input(na) 
		if(abort) exit 
		xc=0.0 
		yc=0.0 
		do i=1,nbn(na) 
			xc=xc+x(bn(na,i)) 
			yc=yc+y(bn(na,i)) 
		end do 
		xc=xc/nbn(na) 
		yc=yc/nbn(na) 
     
		call plabel3(na,xc,yc,bnl_sz,yellow) 

		call mess_laf 
		call IWinOpen(999,1,34,8) 
		call IWinOutStringXY(2,1,'AREA:') 
		call IWinOutIntegerXY(8,1,na,8) 
		call IWinOutStringXY(2,2,'X centroid:') 
		call IWinOutDoubleXY(12,2,xc,frmt(nfrmt_gen)) 
		call IWinOutStringXY(2,3,'Y cdntroid:') 
		call IWinOutDoubleXY(12,3,yc,frmt(nfrmt_gen)) 
     
		call IWinOutCentre(8,'Press any key to continue') 
		call key_pause 
		call IGrPlotMode('N') 
		call IWinClose(1) 
	end do

end subroutine show_area_keyboard                                                   
!----------------------------------------------------------------------
subroutine contour_n_values(prop,cmin,cmax,cint) !,ncol_tot)
    use gb 
	implicit none

    integer :: i, j, pnt, i1, i2, i3 
    real :: rmu 
    real :: px(2), py(2), prop(nn), cmin, cmax, cint, cntr, emin, emax 
    !
    !     contour function over elements
     
     
    if(do_ncolours) then ! white contours
        call IGrColourN(ncol_cntr) 
    else 
        call col_num(cmin,cmax,int((cmax-cmin)/cint)+1) 
    endif 
     
    cntr=cmin 
    j=1 
    do  
		if(.not. do_ncolours)  call IGrColourN(cm(j)) 
     
		do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			I1=In(I,1) 
			I2=In(I,2) 
			I3=In(I,3) 
			Emin=Min(prop(I1),prop(I2),prop(I3)) 
			Emax=Max(prop(I1),prop(I2),prop(I3)) 
         
			If (cntr.ge.Emin .And. cntr.le.Emax) Then 
				Pnt=0 
				If (abs(prop(i3)-prop(i1)).lt.1e-20) Then 
					If (abs(prop(i2)-prop(i1)).lt.1e-20) Then 
						cycle 
					Endif 
				Endif 
				If (abs(prop(I1)-prop(I2)).gt.1e-20) Then 
					rmu=(cntr-prop(I2))/(prop(i1)-prop(i2)) 
					If (rmu.ge.0.0 .And. rmu.le.1.0) Then 
						pnt=pnt+1 
						Px(pnt)=rmu*X(i1)+(1.0-rmu)*X(i2) 
						Py(pnt)=rmu*Y(i1)+(1.0-rmu)*Y(i2) 
					Endif 
				Else 
					If (abs(prop(i1)-cntr).lt.1e-20) Then 
						Px(1)=X(i1) 
						Py(1)=Y(i1) 
						Px(2)=X(i2) 
						Py(2)=Y(i2) 
						pnt=2 
					Endif 
				Endif 
				If (pnt.lt.2) Then 
					If (abs(prop(i2)-prop(i3)).gt.1e-20) Then 
						rmu=(cntr-prop(i3))/(prop(i2)-prop(i3)) 
						If (rmu.ge.0.0 .And. rmu.lt.1.0) Then 
							pnt=pnt+1 
							Px(pnt)=rmu*X(i2)+(1.0-rmu)*X(i3) 
							Py(pnt)=rmu*Y(i2)+(1.0-rmu)*Y(i3) 
						Endif 
					Else 
						If (abs(prop(i2)-cntr).lt.1e-20) Then 
							Px(1)=X(i2) 
							Py(1)=Y(i2) 
							Px(2)=X(i3) 
							Py(2)=Y(i3) 
							pnt=2 
						Endif 
					Endif 
				Endif 
				If (pnt.lt.2) Then 
					If (abs(prop(i3)-prop(i1)).gt.1e-20) Then 
						rmu=(cntr-prop(i1))/(prop(i3)-prop(i1)) 
						If (rmu.ge.0.0 .And. rmu.lt.1.0) Then 
							pnt=pnt+1 
							Px(pnt)=rmu*X(i3)+(1.0-rmu)*X(i1) 
							Py(pnt)=rmu*Y(i3)+(1.0-rmu)*Y(i1) 
						Endif 
					Else 
						If (abs(prop(i3)-cntr).lt.1e-20) Then 
							Px(1)=X(i3) 
							Py(1)=Y(i3) 
							Px(2)=X(i1) 
							Py(2)=Y(i1) 
							pnt=2 
						Endif 
					Endif 
				Endif 
				If (pnt.eq.2) Then 
					call IMouseCursorHide 
					call IGrMoveTo(Px(1),Py(1)) 
					call IGrLineTo(Px(2),Py(2)) 
				Endif 
			Endif 
		end do 
     
		cntr=cntr+cint 
		j=j+1 
		if (cntr.gt.cmax) exit
	end do 

end subroutine contour_n_values                                                     
!----------------------------------------------------------------------
subroutine check_vert(nvert,px,py) 
	implicit none

	integer :: i, j, kk, nvert    
	real :: px(5),py(5) 

    !     loop over the vertices and check to see that they don't have
    !     the same x- y-coordinates within a certain tolerance.  if they
    !     do then get rid of duplicates.  otherwise the routine will leave
    !     blanks spots in the plot.
    do i=1,nvert
		do j=i+1,nvert
			if(abs(px(i)-px(j)).lt.1.e-37 .and.  & 
			abs(py(i)-py(j)).lt.1.e-37) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				do  kk=j,nvert-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					px(kk)=px(kk+1) 
					py(kk)=py(kk+1) 
				end do 
				nvert=nvert-1 
			endif 
		end do
    end do

end subroutine check_vert                                                           
!----------------------------------------------------------------------
subroutine colfil_n_values 
    use gb 
	implicit none

    integer :: i, i1, i2, i3
	real(dr) :: xc,yc
	real :: x1, x2, x3, y1, y2, y3, x12, x13, x23, y12, y13, y23 
    
    call col_num(0.,1.,ncfill_tot) 
    !
    call IGrFillPattern(4,0,0) 
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        i1=in(i,1) 
        i2=in(i,2) 
        i3=in(i,3) 
        x1=x(i1) 
        x2=x(i2) 
        x3=x(i3) 
        y1=y(i1) 
        y2=y(i2) 
        y3=y(i3) 
        if(cbin(i1).eq.cbin(i2) .and. cbin(i1).eq.cbin(i3)) then 
            if(cbin(i1).gt.ncfill_tot) then 
                call IGrColourN(black) 
            else 
                call IGrColourN(cm(cbin(i1))) 
            endif 
            call IGrTriangle(x1,y1,x2,y2,x3,y3) 
        else 
            call find_centroid(i,xc,yc) 
            x12=.5*x1+.5*x2 
            y12=.5*y1+.5*y2 
            x13=.5*x1+.5*x3 
            y13=.5*y1+.5*y3 
            x23=.5*x2+.5*x3 
            y23=.5*y2+.5*y3 
            if(cbin(i1).gt.ncfill_tot) then 
                call IGrColourN(black) 
            else 
                call IGrColourN(cm(cbin(i1))) 
            endif 
            call IGrTriangle(x1,y1,x12,y12,sngl(xc),sngl(yc)) 
            call IGrTriangle(x1,y1,x13,y13,sngl(xc),sngl(yc)) 
            if(cbin(i2).gt.ncfill_tot) then 
                call IGrColourN(black) 
            else 
                call IGrColourN(cm(cbin(i2))) 
            endif 
            call IGrTriangle(x2,y2,x12,y12,sngl(xc),sngl(yc)) 
            call IGrTriangle(x2,y2,x23,y23,sngl(xc),sngl(yc)) 
            if(cbin(i3).gt.ncfill_tot) then 
                call IGrColourN(black) 
            else 
                call IGrColourN(cm(cbin(i3))) 
            endif 
            call IGrTriangle(x3,y3,x13,y13,sngl(xc),sngl(yc)) 
            call IGrTriangle(x3,y3,x23,y23,sngl(xc),sngl(yc)) 
        endif 
    end do 

end subroutine colfil_n_values                                                      
!----------------------------------------------------------------------
subroutine p_n_summary 
    use gb 
	implicit none

    integer :: i, i1, i2, i3, nch_nd
	real(dr) :: x1, x2, x3, y1, y2, y3
    character(80) :: label1 
    real :: bb(3), ch_area , det
     
    real, allocatable :: ch_area_n(:) 
    if(allocated(ch_area_n)) then 
        deallocate(hydlist,nicon_hyd,icon_hyd) 
    endif 
    allocate(ch_area_n(nn),stat=ialloc) 
    call check_alloc(ialloc,'Nodal area array') 
     
    ch_area_n(:)=0.0 
     
    ch_area=0.0 
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        i1=in(i,1) 
        i2=in(i,2) 
        i3=in(i,3) 
        x1=x(i1) 
        x2=x(i2) 
        x3=x(i3) 
        y1=y(i1) 
        y2=y(i2) 
        y3=y(i3) 
        bb(1) = y2-y3 
        bb(2) = y3-y1 
        bb(3) = y1-y2 
        det=(bb(1)*x1+bb(2)*x2+bb(3)*x3)/2. 
        if(check(node(i1),chosen)) then 
            ch_area=ch_area+det/3.0 
            ch_area_n(i1)=ch_area_n(i1)+det/3.0 
        endif 
        if(check(node(i2),chosen))  then 
            ch_area=ch_area+det/3.0 
            ch_area_n(i2)=ch_area_n(i2)+det/3.0 
        endif 
        if(check(node(i3),chosen))  then 
            ch_area=ch_area+det/3.0 
            ch_area_n(i3)=ch_area_n(i3)+det/3.0 
        endif 
    end do 

    nch_nd=0 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),chosen)) nch_nd=nch_nd+1 
    end do 
     
    open(8,file=cur_prefix(:flen)//'.node_area',form='formatted') 
    write(8,2) ch_area,nch_nd 
    write(8,*) ' ' 
    do i=1,nn 
        if(check(node(i),chosen))  then 
            write(8,*) i, ch_area_n(i) 
        end if 
    end do 

    write(label1,2) ch_area,nch_nd 
    2     format(' Chosen area is ',1pe15.5,' in ',i7,' nodes') 
    call mess_wait(Label1) 
     
     
    close(8) 

end subroutine p_n_summary                                                          
!----------------------------------------------------------------------
subroutine colcon_n_values(prop,cmin,cmax,cint) 
    use gb 
	implicit none

    integer :: i, j, i1, i2, i3, ic, ia, ib, nvert
	real :: x1, x2, x3, y1, y2, y3, rmu1, rmu2, rmu3
	real :: xa, xb, xc, ya, yb, yc, ua, ub, uc, rmunc, rmuac, rmuab1, rmuab2, rmucb
	real :: px(5), py(5), prop(nn), cmin, cmax, cint, u1, u2, u3, emin, emax
    logical :: finished 
    !
    call IGrFillPattern(4,0,0) 
    call col_num(cmin,cmax,int((cmax-cmin)/cint)) 
    !     Loop over contours
    finished=.false. 

    do j=1,int((cmax-cmin)/cint)
		call IGrColourN(cm(j)) 
		!       contour node property over elements
		do  i=1,ne 
			i1=in(i,1) 
			i2=in(i,2) 
			i3=in(i,3) 
			u1=prop(i1) 
			u2=prop(i2) 
			u3=prop(i3) 
			emin=min(u1,u2,u3) 
			emax=max(u1,u2,u3) 
         
			!         Skip element if values outside contouring range
			if(emin.ge.cmax .or. emax.le.cmin) cycle 
         
			x1=x(i1) 
			x2=x(i2) 
			x3=x(i3) 
			y1=y(i1) 
			y2=y(i2) 
			y3=y(i3) 

			!         Check if all values the same
			if(abs(u1-u2).le.1.e-37 .and.  & 
			abs(u2-u3).le.1.e-37) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				if(u1.ge.col_cntr(j) .and. u1.lt.col_cntr(j+1)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					call IGrTriangle(x1,y1,x2,y2,x3,y3) 
				endif 
			else 
				!           Determine which corner projects on other side (0 <= rmu < 1)
				if (abs(u2-u3).gt.1.e-37) then 
					rmu1=(u1-u3)/(u2-u3) 
					if(rmu1.ge.0.0 .and. rmu1.le.1.0) then 
						ic=i1 
						if(u2.lt.u3) then 
							ia=i2 
							ib=i3 
						else 
							ia=i3 
							ib=i2 
						endif 
					endif 
				endif 
				if (abs(u3-u1).gt.1.e-37) then 
					rmu2=(u2-u1)/(u3-u1) 
					if(rmu2.ge.0.0 .and. rmu2.le.1.0) then 
						ic=i2 
						if(u1.lt.u3) then 
							ia=i1 
							ib=i3 
						else 
							ia=i3 
							ib=i1 
						endif 
					endif 
				endif 
				if (abs(u1-u2).gt.1.e-37) then 
					rmu3=(u3-u2)/(u1-u2) 
					if(rmu3.ge.0.0 .and. rmu3.le.1.0) then 
						ic=i3 
						if(u1.lt.u2) then 
							ia=i1 
							ib=i2 
						else 
							ia=i2 
							ib=i1 
						endif 
					endif 
				endif 
				xa=x(ia) 
				xb=x(ib) 
				xc=x(ic) 
				ya=y(ia) 
				yb=y(ib) 
				yc=y(ic) 
				ua=prop(ia) 
				ub=prop(ib) 
				uc=prop(ic) 
				!           This is the fractional distance of c on ab as measured from a
				rmunc=(uc-ua)/(ub-ua) 
             
				!           These are the projections of the 1 and 2 contours on side ab
				rmuab1=(col_cntr(j)-ua)/(ub-ua) 
				rmuab2=(col_cntr(j+1)-ua)/(ub-ua) 
				!
				!           Skip if both contours miss element
				if(rmuab1.ge.1.0 .or. rmuab2.le.0.0) cycle

				!           Lower contour misses element, set fill vertex 1 at a
				if(rmuab1.le.0.0) then 
					px(1)=xa 
					py(1)=ya 
					nvert=1 
					!             Upper contour crosses below projection of c on ab
					if(rmuab2.le.rmunc) then 
						px(2)=rmuab2*xb+(1.0-rmuab2)*xa 
						py(2)=rmuab2*yb+(1.0-rmuab2)*ya 
						rmuac=(col_cntr(j+1)-ua)/(uc-ua) 
						px(3)=rmuac*xc+(1.0-rmuac)*xa 
						py(3)=rmuac*yc+(1.0-rmuac)*ya 
						nvert=3 
					else if(rmuab2.lt.1.0) then 
						px(2)=xc 
						py(2)=yc 
						rmucb=(col_cntr(j+1)-uc)/(ub-uc) 
						px(3)=rmucb*xb+(1.0-rmucb)*xc 
						py(3)=rmucb*yb+(1.0-rmucb)*yc 
						px(4)=rmuab2*xb+(1.0-rmuab2)*xa 
						py(4)=rmuab2*yb+(1.0-rmuab2)*ya 
						nvert=4 
					else 
						px(2)=xc 
						py(2)=yc 
						px(3)=xb 
						py(3)=yb 
						nvert=3 
						finished=.true. 
					endif 
				else if(rmuab1.le.rmunc) then 
					px(1)=rmuab1*xb+(1.0-rmuab1)*xa 
					py(1)=rmuab1*yb+(1.0-rmuab1)*ya 
					rmuac=(col_cntr(j)-ua)/(uc-ua) 
					px(2)=rmuac*xc+(1.0-rmuac)*xa 
					py(2)=rmuac*yc+(1.0-rmuac)*ya 
					nvert=2 
					!             Upper contour crosses below projection of c on ab
					if(rmuab2.le.rmunc) then 
						rmuac=(col_cntr(j+1)-ua)/(uc-ua) 
						px(3)=rmuac*xc+(1.0-rmuac)*xa 
						py(3)=rmuac*yc+(1.0-rmuac)*ya 
						px(4)=rmuab2*xb+(1.0-rmuab2)*xa 
						py(4)=rmuab2*yb+(1.0-rmuab2)*ya 
						nvert=4 
					else if(rmuab2.lt.1.0) then 
						px(3)=xc 
						py(3)=yc 
						rmucb=(col_cntr(j+1)-uc)/(ub-uc) 
						px(4)=rmucb*xb+(1.0-rmucb)*xc 
						py(4)=rmucb*yb+(1.0-rmucb)*yc 
						px(5)=rmuab2*xb+(1.0-rmuab2)*xa 
						py(5)=rmuab2*yb+(1.0-rmuab2)*ya 
						nvert=5 
					else 
						px(3)=xc 
						py(3)=yc 
						px(4)=xb 
						py(4)=yb 
						nvert=4 
						finished=.true. 
					endif 
				else if(rmuab1.lt.1.0) then 
					px(1)=rmuab1*xb+(1.0-rmuab1)*xa 
					py(1)=rmuab1*yb+(1.0-rmuab1)*ya 
					rmucb=(col_cntr(j)-uc)/(ub-uc) 
					px(2)=rmucb*xb+(1.0-rmucb)*xc 
					py(2)=rmucb*yb+(1.0-rmucb)*yc 
					nvert=2 
					if(rmuab2.lt.1.0) then 
						rmucb=(col_cntr(j+1)-uc)/(ub-uc) 
						px(3)=rmucb*xb+(1.0-rmucb)*xc 
						py(3)=rmucb*yb+(1.0-rmucb)*yc 
						px(4)=rmuab2*xb+(1.0-rmuab2)*xa 
						py(4)=rmuab2*yb+(1.0-rmuab2)*ya 
						nvert=4 
					else 
						px(3)=xb 
						py(3)=yb 
						nvert=3 
						finished=.true. 
					endif 
				endif 
				call check_vert(nvert,px,py) 
				if(nvert.gt.2) then 
					if(nvert.eq.3) then 
						call IGrTriangle(px(1),py(1),px(2),py(2),px(3),py(3)) 
					else if(nvert.eq.4) then 
						call IGrTriangle(px(1),py(1),px(2),py(2),px(3),py(3)) 
						call IGrTriangle(px(1),py(1),px(3),py(3),px(4),py(4)) 
					else 
						call IGrPolygonSimple(px,py,nvert) 
					endif 
				endif 
			endif 
		end do 
     
	end do

end subroutine colcon_n_values                                                      
!----------------------------------------------------------------------
subroutine pick_abnode(p_node,mhelp) 
    use gb 
	implicit none

    integer :: i, p_node 
    character*(*) :: mhelp 
    logical :: right 
    real(dr) :: xm,ym, dist_min, f1 
    !
    call mouse_show_read(xm,ym,right,mhelp) 
    if(right) then 
        abort=.true. 
        return 
    endif 
    dist_min=1.0e20 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),any_bndy)) then 
            if(plan_view)then 
                f1=sqrt((xm-x(i))**2+((ym-y(i)))**2) 
            else 
                f1=sqrt((xm-x(i))**2+((ym-y(i))*xy_ratio)**2) 
            endif 
            if(f1.lt.dist_min) then 
                p_node=i 
                dist_min=f1 
            endif 
        endif 
    end do 

end subroutine pick_abnode                                                          
!----------------------------------------------------------------------
subroutine save_conns 
    use gb 
	implicit none

	integer :: i, j

    !     just ascii for now
    ofile=cur_prefix(:flen)//'node_connection.lst' 
    open(98,file=ofile,status='unknown') 
     
    !     Get connections
    call node_connections 
     
    write(98,*) 'sorted node connections ' 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        write(98,10) i,(icon(i,j),j=1,nicon(i)) 
        10      format(i7,3x,18i7) 
    end do 
    close(98) 

end subroutine save_conns                                                           
!----------------------------------------------------------------------
subroutine node_connections 
    use gb 
	implicit none

	integer :: i, j, k, l, node1, node2, i1, i2, ic, n1, n2

    integer new_order(maxnicon),icon_w(maxnicon) ! fred
    integer eicon_w(maxnicon,2) ! fred
    real angle(maxnicon) ! fred
     
    if(.not. recalc_nicon) return 
     
   
    if(allocated(nicon)) deallocate(nicon,icon,eicon) 
    allocate(nicon(nn),icon(nn,maxnicon),eicon(nn,maxnicon,2),  & 
    stat=ialloc) 
    call check_alloc(ialloc,'Node connection arrays') 
     
    !     Clear connection data
    nicon(:)=0 
    icon(:,:)=0 
    eicon(:,:,:)=0 
    eicon(:,:,:)=0 
     
    call gb_message('Node connections (element loop)...') 

    do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        node1=in(l,1) 
        node2=in(l,2) 
        call make_list(l,node1,node2) 
        node2=in(l,3) 
        call make_list(l,node1,node2) 
        node1=in(l,2) 
        node2=in(l,1) 
        call make_list(l,node1,node2) 
        node2=in(l,3) 
        call make_list(l,node1,node2) 
        node1=in(l,3) 
        node2=in(l,1) 
        call make_list(l,node1,node2) 
        node2=in(l,2) 
        call make_list(l,node1,node2) 
        call gb_progress(int(real(l)/real(ne)*100)) 
    end do 
	call gb_message_close

    !     Compute angles and sort
    call gb_message('Node connections (node loop)...') 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(nicon(i).gt.2) then 
            i1=icon(i,1) 
            !         Change i1 to downstream boundary node if in list
            do  j=1,nicon(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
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

            do  j=1,nicon(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
                i2=icon(i,j) 
                if(i2.eq.i1) then 
                    angle(j)=0.0 
                else 
                    call int_angle(x(i2),y(i2),x(i),y(i),x(i1),y(i1),angle(j)) 
                endif 
            end do 
            call indexx(nicon(i),angle,new_order,maxnicon) 
            !
            !         Copy orig sorted to work array
            do  j=1,nicon(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
                icon_w(j)=icon(i,new_order(j)) 
                eicon_w(j,1)=eicon(i,new_order(j),1) 
                eicon_w(j,2)=eicon(i,new_order(j),2) 
            end do 
            !
            !         Copy work to orig
            do  j=1,nicon(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
                icon(i,j)=icon_w(j) 
                eicon(i,j,1)=eicon_w(j,1) 
                eicon(i,j,2)=eicon_w(j,2) 
            end do 
            !
        endif 
        call gb_progress(int(real(i)/real(nn)*100)) 
    end do 
	call gb_message_close
     
    recalc_nicon=.false. 

end subroutine node_connections                                                     
!----------------------------------------------------------------------
subroutine make_list(nel,node1,node2) 
    use gb 
	implicit none

	integer :: j, node1, node2, nel
    logical :: lsted 
     
    lsted=.false. 
    if (nicon(node1).gt.0) then 
        do  j=1,nicon(node1)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             
            if (node2.eq.icon(node1,j)) then 
                lsted=.true. 
                if(eicon(node1,j,1) /= nel) then 
                    eicon(node1,j,2)=nel 
                endif 
            endif 
        end do 
    endif 
    if (.not. lsted) then 
        nicon(node1)=nicon(node1)+1 
        icon(node1,nicon(node1))=node2 
        eicon(node1,nicon(node1),1)=nel 
    endif 

end subroutine make_list                                                            
!----------------------------------------------------------------------
subroutine nd_input(nde) 
    use gb 
	implicit none

	integer :: nde
	integer :: kexit

    external ndnum_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,7) 
    call IFormLoad('w',formdir(:frmlen)//'ndnum.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutInteger(501,nde) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,ndnum_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('node_num.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return
        case default
			call IWinClose(1) 
			call IFormGetInteger(501,nde) 
            exit
        end select
    end do

end subroutine nd_input                                                             
!----------------------------------------------------------------------
subroutine ndnum_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk, nde

    select case (ifield)
	case (501) 
        call IFormGetInteger(501,nde) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(nde.lt.1) then 
            call warn_wait  & 
            ('Node number < 1 ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(nde.gt.nn) then 
            call warn_wait  & 
            ('Node number > nn ... will mod(nde,nn)') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,mod(nde,nn)) 
        endif 
    end select 

end subroutine ndnum_form_chk                                                       
!----------------------------------------------------------------------
subroutine area_input(na) 
    use gb 
	implicit none

	integer :: na
	integer :: kexit

    external areanum_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,7) 
    call IFormLoad('w',formdir(:frmlen)//'areanum.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutInteger(501,na) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,areanum_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('area_num.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return
        case default
			call IWinClose(1) 
			call IFormGetInteger(501,na) 
            exit
        end select
    end do

end subroutine area_input                                                             
!----------------------------------------------------------------------
subroutine areanum_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk, na

    select case (ifield)
	case (501) 
        call IFormGetInteger(501,na) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(na.lt.1) then 
            call warn_wait  & 
            ('Area number < 1 ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(na.gt.area) then 
            call warn_wait  & 
            ('Area number > area ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,area) 
        endif 
    end select 

end subroutine areanum_form_chk                                                       
!----------------------------------------------------------------------
subroutine press_head 
    use gb 
	implicit none

	integer :: i

    !     Assuming the current prop file is hydraulic head make pressure head
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        nprop(i)=nprop(i)-y(i) 
    end do 

end subroutine press_head                                                           
!----------------------------------------------------------------------
subroutine cnode_props 
    use gb 
	implicit none

    integer :: i, len

    len=len_trim(cur_nprp_name) 
    ofile=cur_prefix(:flen)//'.nch_nprop_list.'//  & 
    cur_nprp_name(:len) 
     
     
    call message(' Saving file '//ofile) 
    open(12,file=ofile,status='unknown',form='formatted') 
     
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),chosen)) then 
            write(12,*) i,nprop(i) 
        endif 
    end do 
     
    close(12) 
    call IWinClose(1) 

end subroutine cnode_props                                                          
!----------------------------------------------------------------------
subroutine cnode_xyz 
    use gb 
	implicit none

    integer :: i, len
     
    len=len_trim(cur_nprp_name) 
    ofile=cur_prefix(:flen)//'.nch_xyz_list.'//  & 
    cur_nprp_name(:len) 
     
     
    call message(' Saving file '//ofile) 
    open(12,file=ofile,status='unknown',form='formatted') 
     
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(node(i),chosen)) then 
            write(12,*) i,x(i),y(i),nprop(i) 
        endif 
    end do 
     
    close(12) 
    call IWinClose(1) 

end subroutine cnode_xyz                                                            
!----------------------------------------------------------------------
subroutine write_prop_2_gms 
    use gb 
	implicit none

    integer :: i, len
     
    len=len_trim(cur_nprp_name) 
    ofile=cur_prefix(:flen)//'.nprop_to_gms_scalar.'//  & 
    cur_nprp_name(:len)//'.scl' 
     
     
    call message(' Saving file '//ofile) 
    open(12,file=ofile,status='unknown',form='formatted') 
     
    write(12,'(a)') 'DATASET' 
    write(12,'(a)') 'OBJTYPE mesh2d' 
    write(12,'(a)') 'BEGSCL' 
    write(12,'(a2,1x,i6)') 'ND',nn 
    write(12,'(a)') 'NAME '//cur_nprp_name 
    write(12,'(a)') 'TS  0.0    .0000' 
    write(12,'(e15.8)') (nprop(i),i=1,nn) 
    write(12,'(a)') 'ENDDS' 
     
    close(12) 
    call IWinClose(1) 

end subroutine write_prop_2_gms                                                     
!----------------------------------------------------------------------
subroutine read_gms_scalar 
    use gb 
	implicit none

    integer :: i, nd_pos, ts_pos, nnp 
    integer :: nfil, ifil, ifil_old
    character(80) :: scl_file(maxfil) 
    character(80) ::  line
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,'*.scl',scl_file,nfil) !fred .scl assumed gms scalar extension
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No GMS scalar (.scl) files exist',' ') 
        abort=.true. 
        return 
    endif 
     
	ifil_old=ifil
	call scrl_menu(scl_file,nfil,nwx,nwy,'GMS scalar files ','scl.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default

		ofile=scl_file(ifil) 
     
     
		call message(' Reading '//ofile//'...Please wait ') 
		open(98,file=ofile,form='formatted') 
     
     
		! first line must be DATASET or abort
		read(98,'(a)') line 
		i=index(line,'DATASET') 
		if(index(line,'DATASET') == 0) then 
			!write'This file is not in GMS ascii data format')
		endif 
     
		! find ND line, read nnp
		do 
			read(98,'(a)') line 
			nd_pos=index(line,'ND ') 
			if(nd_pos /= 0) then 
				read(line(nd_pos+2:),*) nnp 
				exit 
			else 
				cycle 
			endif 
		end do 
     
     
		! find TS line, then read nnp following values
		do 
			read(98,'(a)') line 
			ts_pos=index(line,'TS ') 
			if(ts_pos /= 0) then 
				read(98,*) (nprop(i),i=1,nnp) 
				exit 
			else 
				cycle 
			endif 
		end do 
     
     
		close(98) 
		call IWinClose(1) 
	end select
     
end subroutine read_gms_scalar                                                      
!----------------------------------------------------------------------
subroutine read_raw_ascii_nprop 
    use gb 
	implicit none

	integer :: i

    ofile='raw_ascii_nprop.dat' 

    call message(' Reading '//ofile//'...Please wait ') 
    open(98,file=ofile,form='formatted') 
     
     
    read(98,*,iostat=status) (nprop(i),i=1,nn) 
    if(status /= 0) then 
        call message(' ERROR: Reading '//ofile) 
        call key_pause 
    endif 
    
    close(98) 
    call IWinClose(1) 
     
end subroutine read_raw_ascii_nprop                                                       
