!----------------------------------------------------------------------
subroutine element_menu 
    use gb 
	implicit none
	     
    logical same 

	integer :: inopt, my_IMenuTwo, ncf_calc

	integer :: iopt
	character(11) :: option_list(15)
	option_list=(/	'Info',  & 
					'Refine',  & 
					'Pick',  & 
					'---------',  & 
					'Assign',  & 
					'Krige',  & 
					'Transform',  & 
					'Get eprop',  & 
					'Save eprop',  & 
					'Contour',  & 
					'Fill',  & 
					'Name',  & 
					'---------',  & 
					'Vectors',  & 
					'Xtras'  &
				 /)

    same=.true. 
    do_eprps=.true. 
    do_pname=.true. 
     
    if(cint_e.lt.1.e-20) then 
        call set_cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot) 
    endif 

	iopt=1
	do
		call vmenu(option_list,15,nwx,nwy,'Elements','elem.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			inopt=my_IMenuTwo('Mouse','Keyboard','Input how? ',1,1) 
			if(inopt.eq.1) then 
				call show_element_mouse 
			else 
				call show_element_keyboard 
			endif 
		case (2) 
			call refine_chosen(.true.) 
		case (3) 
			call p_element_menu 
		case (5) 
			call assign_e_prop 
			same=.false. 
		case (6) 
			!
			call krig_e_menu 
			same=.false. 
		case (7) 
			call transform_e_menu 
			same=.false. 
		case (8) 
			call check_save_eprop(same) 
			call read_eprp 
			if(abort) cycle
			call do_screen_plot 
			same=.true. 
		case (9) 
			call save_eprp 
			if(abort) cycle 
			same=.true. 
		case (10) 
			call cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot,do_econtours,do_ecolours) 
			if(abort) cycle
			contours=.true. 
			fills=.false. 
			call do_screen_plot 
			same=.false. 
		case (11) 
			call fill_params(eprop,ne,ncf_calc,ecfill_tot,isort_e) 
			if(abort) cycle
			fills=.true. 
			contours=.false. 
			call do_screen_plot 
			same=.false. 
		case (12) 
			call c_prop_form(nfrmt_ep,cur_eprp_name) 
		case (14) 
			call vector_menu 
		case (15) 
			call elem_xtras_menu 
		end select
	end do

    if(.not. same) call check_save_eprop(same) 
    do_eprps=.false. 
    do_pname=.false. 
    contours=.true. 
    fills=.false. 

end subroutine element_menu                                                         
!----------------------------------------------------------------------
subroutine read_raw_ascii_eprop 
    use gb 
	implicit none

	integer :: i

    ofile='raw_ascii_eprop.dat' 

    call message(' Reading '//ofile//'...Please wait ') 
    open(98,file=ofile,form='formatted') 
     
     
    read(98,*,iostat=status) (eprop(i),i=1,ne) 
    if(status /= 0) then 
        call message(' ERROR: Reading '//ofile) 
        call key_pause 
    endif 
    
    close(98) 
    call IWinClose(1) 
     
end subroutine read_raw_ascii_eprop                                                       
!----------------------------------------------------------------------
subroutine convert_ech_ascii 
    use gb 
	implicit none

	integer :: k, itrunc, len
	integer :: nfil
    character(80) :: file_list(maxfil) 
	     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.echos.'//'*',file_list,nfil) 
     
    if(nfil.le.0) return 
     
    itrunc=index(file_list(1),'.echos.') 
     
    do k=1,nfil 
        len=len_trim(file_list(k)) 
        call read_ech_file(file_list(k)(:len),.true.) 
         
        cur_ech_name=file_list(k)(itrunc+7:) 
        ofile=cur_prefix(:flen)//'.ascii_echos.'//cur_ech_name 
        call save_ech_file_ascii(ofile) 
    end do 
     

end subroutine convert_ech_ascii                                                    
!----------------------------------------------------------------------
subroutine read_e_chosen 
    use gb 
	implicit none
	     
	integer :: i, itrunc
	integer :: nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.echos.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No chosen element files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'echos prefix_list array') 
    itrunc=index(file_list(1),'.echos.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+7:) 
    end do 
  
    ifil_old=ifil 
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Chosen element files ','echosen.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_ech_name=file_list(ifil)(itrunc+7:) 
		call read_ech_file(file_list(ifil),.false.) 
    end select
     
    deallocate(prefix_list) 
     
end subroutine read_e_chosen                                                        
!----------------------------------------------------------------------
subroutine read_ech_file(ifile,quiet) 
    use gb 
	implicit none
	     
	integer :: i, ityp2, my_IMenuTwo
    character(*) :: ifile 
	logical :: quiet
     
    logical,allocatable :: togon(:) 
    allocate(togon(ne),stat=ialloc) 
    call check_alloc(ialloc,'Chosen element arrays') 
     
    open(9,file=ifile,status='unknown',form='unformatted') 
    read(9,iostat=status) cur_ech_name 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read header, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif

    read(9,iostat=status) (togon(i),i=1,ne) 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read chosen element data, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif
	
	if(quiet) then
		do i=1,ne 
			call clear(elem(i),chosen) 
			if(togon(i)) then 
				call set(elem(i),chosen) 
			endif 
		end do 
	else
		ityp2=my_IMenuTwo('Replace','Toggle','Treat chosen element set how? ',1,1) 
		if(ityp2.eq.1) then 
			do i=1,ne 
				call clear(elem(i),chosen) 
				if(togon(i)) then 
					call set(elem(i),chosen) 
				endif 
			end do 
			call do_screen_plot 
		else if(ityp2.eq.2) then 
			do i=1,ne 
				if(togon(i)) then 
					call e_toggle(i) 
				endif 
			end do 
		endif 
	endif
     
    close(9) 
    deallocate(togon) 

end subroutine read_ech_file                                                        
!----------------------------------------------------------------------
subroutine read_e_chosen_ascii 
    use gb 
	implicit none

	integer :: i, itrunc
	integer :: nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.ascii_echos.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No chosen element files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'Echos prefix_list array') 
    itrunc=index(file_list(1),'.ascii_echos.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+13:) 
    end do 
     
	ifil_old=ifil
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Chosen element files ','echosen.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_ech_name=file_list(ifil)(itrunc+13:) 
		call read_ech_file_ascii(file_list(ifil)) 
	end select

    deallocate(prefix_list) 

end subroutine read_e_chosen_ascii                                                  
!----------------------------------------------------------------------
subroutine read_ech_file_ascii(ifile) 
    use gb 
	implicit none
	     
	integer :: i, ityp2, my_IMenuTwo
    character(*) :: ifile 
     
    logical,allocatable :: togon(:) 
    allocate(togon(ne),stat=ialloc) 
    call check_alloc(ialloc,'Chosen element arrays') 
     
    open(9,file=ifile,status='unknown',form='formatted') 
    read(9,'(a)',iostat=status) cur_ech_name 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read header, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif

    read(9,*,iostat=status) (togon(i),i=1,ne) 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read chosen element data, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif
	
	
	ityp2=my_IMenuTwo('Replace','Toggle','Treat chosen element set how? ',1,1) 
	if(ityp2.eq.1) then 
		do i=1,ne 
			call clear(elem(i),chosen) 
			if(togon(i)) then 
				call set(elem(i),chosen) 
			endif 
		end do 
		call do_screen_plot 
	else if(ityp2.eq.2) then 
		do i=1,ne 
			if(togon(i)) then 
				call e_toggle(i) 
			endif 
		end do 
	endif 
     
    close(9) 
    deallocate(togon) 

end subroutine read_ech_file_ascii                                                  
!----------------------------------------------------------------------
subroutine save_e_chosen 
    use gb 
	implicit none

	integer :: i, len
    
    abort=.false. 
    do
		call get_pname('Chosen element file prefix ',cur_ech_name) 
		if(abort) return 
     
		len=len_trim(cur_ech_name) 
		ofile=cur_prefix(:flen)//'.echos.'//cur_ech_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	end do

    CALL message(' Saving '//ofile) 
    open(9,file=ofile,status='unknown',form='unformatted') 
    write(9) cur_ech_name 
    write(9) (check(elem(i),chosen),i=1,ne) 
    close(9) 
    call IWinClose(1) 

end subroutine save_e_chosen                                                        
!----------------------------------------------------------------------
subroutine save_ech_file_ascii(filename) 
    use gb 
	implicit none

	integer :: i
	     
    character(*) :: filename 
     
    open(9,file=filename,status='unknown',form='formatted') 
    write(9,'(a)') cur_ech_name 
    write(9,*) (check(elem(i),chosen),i=1,ne) 
    close(9) 

end subroutine save_ech_file_ascii                                                  
!----------------------------------------------------------------------
subroutine convert_eprp_ascii 
    use gb 
	implicit none
     
	integer :: k, itrunc, len
	integer :: nfil
    character(80) :: file_list(maxfil) 

    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.eprop.'//'*',file_list,nfil) 
     
    if(nfil.le.0) return 
     
    itrunc=index(file_list(1),'.eprop.') 
     
    do k=1,nfil 
        len=len_trim(file_list(k)) 
        call read_eprp_file(file_list(k)(:len)) 
         
        cur_eprp_name=file_list(k)(itrunc+7:) 
        ofile=cur_prefix(:flen)//'.ascii_eprop.'//cur_eprp_name 
        call save_eprp_file_ascii(ofile) 
    end do 

end subroutine convert_eprp_ascii                                                   
!----------------------------------------------------------------------
subroutine read_eprp 
    use gb 
	implicit none
	     
	integer :: i, itrunc, ncf_calc
    integer :: nfil, ifil, ifil_old       
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.eprop.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No element property files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'Eprop prefix_list array') 
    itrunc=index(file_list(1),'.eprop.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+7:) 
    end do 
     
    ifil_old=ifil 
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Chosen element files ','echosen.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_eprp_name=file_list(ifil)(itrunc+7:) 
		call read_eprp_file(file_list(ifil)) 
    end select

    if(fills) then 
        call fill_params(eprop,ne,ncf_calc,ecfill_tot,isort_e) 
    endif 
     
    deallocate(prefix_list) 

end subroutine read_eprp                                                            
!----------------------------------------------------------------------
subroutine read_eprp_file(ifile) 
    use gb 
	implicit none
	     
    integer :: i
	character(*) :: ifile 
    character(80)       :: dummy 
     
    open(9,file=ifile,status='unknown',form='unformatted') 
    read(9) dummy 

    read(9,iostat=status) (eprop(i),i=1,ne)  
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read element property, file:',ifile) 
	    abort=.true. 
		close(9) 
		return
	endif

    read(9,iostat=status) cmin_e,cmax_e,cint_e,ecol_tot 
	if(status /= 0) then 
		call range_error('FILE READ:','Generating default contouring information, file:',ifile) 
		contours=.true. 
		fills=.false. 
		call set_cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot) 
		close(9) 
		return
	endif

    read(9) contours,fills 
    read(9) do_econtours,do_ecolours 
    read(9) xprop,yprop,propl_sz,propl_ang 
    read(9) nfrmt_func 
    !       legend parameters
    read(9) xcbar_min,ycbar_min,xcbar_max,ycbar_max 
    read(9) cbartl_x,cbarl_sz 
    read(9) nfrmt_cbar 
    read(9) xfbar_min,yfbar_min,xfbar_max,yfbar_max 
    read(9) fbartl_x,fbarl_sz 
    read(9) nfrmt_fbar 
    read(9) ecfill_tot 
    read(9) isort_e 
     
	close(9) 

end subroutine read_eprp_file                                                       
!----------------------------------------------------------------------
subroutine read_eprp_file_ascii(ifile) 
    use gb 
	implicit none
	     
	integer :: i, ncf_calc
    character(*) :: ifile 
    character(80)       :: dummy 
     
    open(9,file=ifile,status='unknown',form='formatted') 
    read(9,'(a)') dummy 

    read(9,*,iostat=status) (eprop(i),i=1,ne)  
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read element property, file:',ifile) 
	    abort=.true. 
		close(9) 
		return
	endif

    read(9,*,iostat=status) cmin_e,cmax_e,cint_e,ecol_tot 
	if(status /= 0) then 
		call range_error('FILE READ:','Generating default contouring information, file:',ifile) 
		contours=.true. 
		fills=.false. 
		call set_cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot) 
		close(9) 
		return
	endif

    read(9,*) contours,fills 
    read(9,*) do_econtours,do_ecolours 
    read(9,*) xprop,yprop,propl_sz,propl_ang 
    read(9,*) nfrmt_func 
    !       legend parameters
    read(9,*) xcbar_min,ycbar_min,xcbar_max,ycbar_max 
    read(9,*) cbartl_x,cbarl_sz 
    read(9,*) nfrmt_cbar 
    read(9,*) xfbar_min,yfbar_min,xfbar_max,yfbar_max 
    read(9,*) fbartl_x,fbarl_sz 
    read(9,*) nfrmt_fbar 
    read(9,*) ecfill_tot 
    read(9,*) isort_e 

	close(9) 
     
    if(fills) then 
        call fill_params(eprop,ne,ncf_calc,ecfill_tot,isort_e) 
    endif 

end subroutine read_eprp_file_ascii                                                 
!----------------------------------------------------------------------
subroutine save_eprp 
    use gb 
	implicit none

	integer i, len
	     
    abort=.false. 
    
	do
		call get_pname('Element property file name ',cur_eprp_name) 
		if(abort) return 
     
		len=len_trim(cur_eprp_name) 
		ofile=cur_prefix(:flen)//'.eprop.'//cur_eprp_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if

	end do
     
    CALL message(' Saving '//ofile) 
    open(9,file=ofile,status='unknown',form='unformatted') 
    write(9) cur_eprp_name 
    write(9) (eprop(i),i=1,ne) 
    if(cint_e.lt.1.e-20) then 
        call set_cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot) 
    endif 
    write(9) cmin_e,cmax_e,cint_e,ecol_tot 
    write(9) contours,fills 
    write(9) do_econtours,do_ecolours 
    write(9) xprop,yprop,propl_sz,propl_ang 
    write(9) nfrmt_func 
    !       legend parameters
    write(9) xcbar_min,ycbar_min,xcbar_max,ycbar_max 
    write(9) cbartl_x,cbarl_sz 
    write(9) nfrmt_cbar 
    write(9) xfbar_min,yfbar_min,xfbar_max,yfbar_max 
    write(9) fbartl_x,fbarl_sz 
    write(9) nfrmt_fbar 
    write(9) ecfill_tot 
    write(9) isort_e 
    close(9) 
    call IWinClose(1) 

    saved=.true. 

end subroutine save_eprp                                                            
!----------------------------------------------------------------------
subroutine save_eprp_file_ascii(filename) 
    use gb 
	implicit none

	integer :: i
	     
    character(*) :: filename 
     
    open(9,file=filename,status='unknown',form='formatted') 
    write(9,'(a)') cur_eprp_name 
    write(9,'(4g20.8)') (eprop(i),i=1,ne) 
    if(cint_e.lt.1.e-20) then 
        call set_cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot) 
    endif 
    write(9,*) cmin_e,cmax_e,cint_e,ecol_tot 
    write(9,*) contours,fills 
    write(9,*) do_econtours,do_ecolours 
    write(9,*) xprop,yprop,propl_sz,propl_ang 
    write(9,*) nfrmt_func 
    !       legend parameters
    write(9,*) xcbar_min,ycbar_min,xcbar_max,ycbar_max 
    write(9,*) cbartl_x,cbarl_sz 
    write(9,*) nfrmt_cbar 
    write(9,*) xfbar_min,yfbar_min,xfbar_max,yfbar_max 
    write(9,*) fbartl_x,fbarl_sz 
    write(9,*) nfrmt_fbar 
    write(9,*) ecfill_tot 
    write(9,*) isort_e 
    close(9) 

end subroutine save_eprp_file_ascii                                                 
!----------------------------------------------------------------------
subroutine elem_xtras_menu 
    use gb 
	implicit none
	     
	integer :: iopt
	character(30) :: option_list(7)
	option_list=(/	'NPROP --> EPROP',  & 
					'Calculate gradient from nprop',  & 
					'Write chosen elements as quads',  & 
					'Element area number --> EPROP',  & 
					'EPROP --> Element area number', &
					'Import raw ascii EPROP',  & 
					'Max angle --> EPROP'  & 
				 /) 

	iopt=1
	do
		call vmenu(option_list,7,nwx,nwy,'Miscellaneous element','extra.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call nprop2eprop 
		case (2) 
			call nprop_gradient2eprop 
		case (3) 
			call sechos_gms_quads 
		case (4) 
			call ean2eprop 
		case (5) 
			call eprop2ean 
		case (6) 
            call read_raw_ascii_eprop 
		case (7) 
			call element_maximum_angle
		end select
	end do
	 
end subroutine elem_xtras_menu                                                      
!----------------------------------------------------------------------
subroutine expand_e_chosen 
    use gb 
	implicit none

	integer :: i

	call tog_n_clr_hidden
     
    do i=1,ne 
		if(check(elem(i),chosen))  then  
			call set(node(in(i,1)),chosen) 
			call set(node(in(i,2)),chosen) 
			call set(node(in(i,3)),chosen) 
		endif
    end do 

	do i=1,ne
		if(check(node(in(i,1)),chosen) .or. check(node(in(i,2)),chosen) .or. check(node(in(i,3)),chosen)) then
			call set(elem(i),chosen) 
		endif
	end do		     

end subroutine expand_e_chosen                                                          
!----------------------------------------------------------------------
subroutine nprop2eprop 
    use gb 
	implicit none

	integer :: i, i1, i2, i3
     
    do i=1,ne 
        i1=in(i,1) 
        i2=in(i,2) 
        i3=in(i,3) 
        eprop(i)=(nprop(i1)+nprop(i2)+nprop(i3))/3.0 
    end do 

end subroutine nprop2eprop                                                          
!----------------------------------------------------------------------
subroutine ean2eprop 
    use gb 
	implicit none

	integer :: i
	     
    do i=1,ne 
        eprop(i)=el_area(i) 
    end do 

end subroutine ean2eprop                                                            
!----------------------------------------------------------------------
subroutine eprop2ean 
    use gb 
	implicit none
	     
	integer :: i

    do i=1,ne 
        el_area(i)=nint(eprop(i)) 
    end do 

end subroutine eprop2ean                                                            
!----------------------------------------------------------------------
subroutine nprop_gradient2eprop 
    use gb 
	implicit none
	     
	integer :: i, i1, i2, i3
	real :: p1, p2, p3
	real :: d1, d2, d3
	real :: g1, g2, g3

    do i=1,ne 
        i1=in(i,1) 
        i2=in(i,2) 
        i3=in(i,3) 
        !       An extremely crude gradient calc
        p1=nprop(i1)-nprop(i2) 
        d1=sqrt((x(i1)-x(i2))**2 +(y(i1)-y(i2))**2) 
        g1=abs(p1/d1) 
        p2=nprop(i2)-nprop(i3) 
        d2=sqrt((x(i2)-x(i3))**2 +(y(i2)-y(i3))**2) 
        g2=abs(p2/d2) 
        p3=nprop(i3)-nprop(i1) 
        d3=sqrt((x(i3)-x(i1))**2 +(y(i3)-y(i1))**2) 
        g3=abs(p3/d3) 
        eprop(i)=max(g1,g2,g3) 
    end do 

end subroutine nprop_gradient2eprop                                                 
!----------------------------------------------------------------------
subroutine check_save_eprop(same) 
    use gb 
	implicit none
	     
    logical same 
    if(.not. same) then 
        if(yesno(' Save changes to element property file? ',1)) then 
            call save_eprp 
        endif 
    endif 

end subroutine check_save_eprop                                                     
!----------------------------------------------------------------------
subroutine transform_e_menu 
    use gb 
	implicit none

	integer :: i, ival, my_IMenuTwo
	real :: constant

	     
    character*50 o_pname 
    real old_eprop(ne) 
	
	integer :: iopt
	character(12) :: option_list(11)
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
		call vmenu(option_list,11,nwx,nwy,'Transform eprop','etrnsfrm.mnu',iopt) !fred help file out of date

		if(iopt == 99) exit  ! user escaped from menu

		if(iopt.lt.7) then 
			ival=my_IMenuTwo('File','Constant','Choose operator? ',1,1) 
			if(ival.eq.1) then 
				do i=1,ne 
					old_eprop(i)=eprop(i) 
				end do 
				o_pname=cur_eprp_name 
				call read_eprp 
				if(abort) exit
				cur_eprp_name=o_pname 
			else 
				call get_value('Constant? ',constant,frmt(nfrmt_ep)) 
			endif 
		endif 

		select case(iopt)
		case (1)
			if(ival.eq.1) then 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=old_eprop(i)+eprop(i) 
				end do 
			else 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=eprop(i)+constant 
				end do 
			endif 
		case(2) 
			if(ival.eq.1) then
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=old_eprop(i)-eprop(i) 
				end do 
			else 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=eprop(i)-constant 
				end do 
			endif 
		case(3) 
			if(ival.eq.1) then 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=old_eprop(i)*eprop(i) 
				end do 
			else 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=eprop(i)*constant 
				end do 
			endif 
		case(4) 
			if(ival.eq.1) then 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=old_eprop(i)/eprop(i) 
				end do 
			else 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=eprop(i)/constant 
				end do 
			endif 
		case(5) 
			if(ival.eq.1) then 
				do i=1,ne 
					if(check(elem(i),chosen))  & 
					eprop(i)=max(old_eprop(i),eprop(i)) 
				end do 
			else 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=max(eprop(i),constant) 
				end do 
			endif 
		case(6) 
			if(ival.eq.1)  then
				do i=1,ne 
					if(check(elem(i),chosen))  & 
					eprop(i)=min(old_eprop(i),eprop(i)) 
				end do 
			else 
				do i=1,ne 
					if(check(elem(i),chosen)) eprop(i)=min(eprop(i),constant) 
				end do 
			endif 
		case(7) 
			do i=1,ne 
				eprop(i)=abs(eprop(i)) 
			end do 
		case(8) 
			do i=1,ne 
				if(eprop(i).gt.0.) then
					eprop(i)=log10(eprop(i)) 
				else 
					eprop(i)=0.0 
				endif 
			end do 
		case(9) 
			do i=1,ne 
				eprop(i)=10**(eprop(i)) 
			end do 
		case(10) 
			do i=1,ne 
				if(eprop(i).gt.0.) then 
					eprop(i)=log(eprop(i)) 
				else 
					eprop(i)=0.0 
				endif 
			end do 
		case(11) 
			do i=1,ne 
				eprop(i)=exp(eprop(i)) 
			end do 
		end select
	end do	 

end subroutine transform_e_menu                                                     
!----------------------------------------------------------------------
subroutine p_element_menu 
    use gb 
	implicit none
	     
    character*50 otitle,dtitle 
    !clean character*14 option(13) 

	integer :: iopt
	character(20) :: option_list(22)
	option_list=(/	'Flip', &
					'Off', &
					'Element', &
					'Rectangle', &
					'Polygon', &   
					'Circle', &
					'Area', &
					'Value', &
					'If = nprop', &
					'Within .OVR', &
					'Intersect .OVR', &
					'Within .GEN', &
					'Within raster', &
					'Expand chosen',  & 
					'---------',  & 
					'Get chosen', &
					'Save chosen', &   
					'Totals', &
					'Bad', &
					'List chosen el', &
					'List chosen el, area', &
					'Get chosen ascii' &
				/) 

    do_chosen=.true. 
    do_nodes=.false. 
    do_segs=.false. 
    call temp_title(2,'Chosen elements',otitle) 
    call do_screen_plot 
    
	iopt=1
	do
		call vmenu(option_list,22,nwx,nwy,'Pick elements','epick.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call tog_e_flip 
		case(2) 
			call tog_e_clr 
		case(3) 
			call tog_e 
		case(4) 
			call tog_e_rect 
		case(5) 
			call tog_e_poly 
		case(6) 
			call tog_e_circ 
		case(7) 
			call tog_e_area 
		case(8) 
			call tog_e_by_value 
		case(9) 
			call tog_e_by_n_value
		case(10)
			call tog_e_within_ovr 
		case(11)
			call tog_e_intersect_ovr 
		case(12)
			call read_gendat_for_size 
			if(abort) cycle
			call tog_e_within_gen 
		case(13)
			call tog_e_within_raster 
		case(14)
			call expand_e_chosen
			call do_screen_plot
		case(16) 
			call read_e_chosen 
			if(abort) cycle
		case(17) 
			call save_e_chosen 
		case(18) 
			call p_el_summary 
		case(19) 
			call tog_e_clr 
			call tog_e_z_or_n_area 
		case(20) 
			call list_chosen_elements 
			!else if(iopt.eq.14)
			! call tog_e_chosen_nodes
		case(21) 
			call list_chosen_elements_areas 
			!else if(iopt.eq.14)
			! call tog_e_chosen_nodes
		case(22) 
			call read_e_chosen_ascii 
		end select
	    if(do_abnd) call plot_area_boundaries 
	end do 	 

    do_chosen=.false. 
    call temp_title(2,otitle,dtitle) 

end subroutine p_element_menu                                                       
!----------------------------------------------------------------------
subroutine list_chosen_elements 
    use gb 
	implicit none
	     
    integer :: i
	character(80) :: elist_file 
     
    abort=.false. 
    
	do
		call get_pname('Element list file name ',elist_file) 
		if(abort) return 
     
		inquire(file=elist_file,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	
	end do
     
    CALL message(' Saving '//elist_file) 
    open(9,file=elist_file,status='unknown',form='formatted') 
    do i=1,ne 
        if(check(elem(i),chosen)) then 
            write(9,*) i 
        endif 
    end do 
    close(9) 

end subroutine list_chosen_elements                                                 
!----------------------------------------------------------------------
subroutine list_chosen_elements_areas 
    use gb 
	implicit none
	     
    integer :: i
	character(80) :: elist_file 
	integer :: i1, i2, i3
	real :: det 

    real bb(3) 
     
    abort=.false. 
    
	do
		call get_pname('Element list file name ',elist_file) 
		if(abort) return 
     
		inquire(file=elist_file,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	
	end do
     
    CALL message(' Saving '//elist_file) 
    open(9,file=elist_file,status='unknown',form='formatted') 
    do i=1,ne 
        if(check(elem(i),chosen)) then 
            i1=in(i,1) 
            i2=in(i,2) 
            i3=in(i,3) 
            BB(1) = Y(i2)-Y(i3) 
            BB(2) = Y(i3)-Y(i1) 
            BB(3) = Y(i1)-Y(i2) 
            DET=(BB(1)*X(i1)+BB(2)*X(i2)+BB(3)*X(i3))/2. 
            write(9,*) i,det 
        endif 
    end do 
    close(9) 

end subroutine list_chosen_elements_areas                                                 
!----------------------------------------------------------------------
subroutine tog_e_z_or_n_area 
    use gb 
	implicit none
	     
    integer :: i, i1, i2, i3
	real :: det
    real bb(3) 
    !  search for bad elements
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        i1=in(i,1) 
        i2=in(i,2) 
        i3=in(i,3) 
        bb(1) = y(i2)-y(i3) 
        bb(2) = y(i3)-y(i1) 
        bb(3) = y(i1)-y(i2) 
        det=(bb(1)*x(i1)+bb(2)*x(i2)+bb(3)*x(i3))/2. 
        if (det.le.0.) then 
            call e_toggle(i) 
        endif 
    end do 

end subroutine tog_e_z_or_n_area                                                    
!----------------------------------------------------------------------
subroutine draw_filled_element(i,fill,size) 
    use gb 
	implicit none

	integer :: i
	real :: sunit, size
	     
    logical fill 
    real(dr) xc,yc 
    !
    call IGrFillPattern(4,0,0) 
    if (fill) then 
        call IGrColourN(yellow) 
    else 
        call IGrColourN(pale_grey) 
    endif 
    sunit=(gxmax-gxmin)/100.0 
    call IMouseCursorHide 
    call find_centroid(i,xc,yc) 
    call IGrCircle(sngl(xc),sngl(yc),sunit*size) 
    call IMouseCursorShow 
    call IGrFillPattern(0,0,0) 

end subroutine draw_filled_element                                                  
!----------------------------------------------------------------------
subroutine assign_e_prop 
    use gb 
	implicit none

	integer :: i
	real :: value
	     
    character*28 prompt 
    !
    value=eprop(1) 
    prompt='Value to be assigned: ' 
    call get_value(prompt,value,frmt(nfrmt_ep)) 
    if(abort) return 
    !
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(elem(i),chosen)) then 
            eprop(i)=value 
        endif 
    end do 
     
    if(cint_e.lt.1.e-20) then 
        call set_cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot) 
    endif 

end subroutine assign_e_prop                                                        
!----------------------------------------------------------------------
subroutine e_toggle(l) 
    use gb 
	implicit none
	
	integer :: l
	     
    select case (pick_mode) 
    case(toggle_it) 
        call toggle(elem(l),chosen) 
    case(turn_it_off) 
        call clear(elem(l),chosen) 
         
    case(turn_it_on) 
        call set(elem(l),chosen) 
    end select 
     
    call draw_filled_element(l,check(elem(l),chosen),sn_sz) 

end subroutine e_toggle                                                             
!----------------------------------------------------------------------
subroutine tog_e_all 
    use gb 
	implicit none

	integer :: i

    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        call toggle(elem(i),chosen) 
        call draw_filled_element(i,check(elem(i),chosen),sn_sz) 
    end do 

end subroutine tog_e_all                                                            
!----------------------------------------------------------------------
subroutine tog_e_poly 
    use gb 
	implicit none
	     
    integer :: i, j, npoly 
    logical :: in_poly 
    logical :: right 
    real(dr) :: bxr(1000),byr(1000) 
    real(dr) :: xc, yc, test 

	test=(gxmax-gxmin)/100.0 

	do
		npoly=0
		
		! get start point
		call mouse_show_read(bxr(1),byr(1),right,'epoly.mse') 
		if(right) return

		i=2
		do
			call rubber_line(bxr(i-1),byr(i-1),bxr(i),byr(i),right,'epoly.mse') 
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
			do  i=1,ne                         
				call find_centroid(i,xc,yc) 
				if(in_poly(npoly,bxr,byr,xc,yc)) then
					call e_toggle(i) 
				endif 
			end do 
		endif
		call IGrPlotMode('N') 

	end do

end subroutine tog_e_poly                                                           
!----------------------------------------------------------------------
subroutine tog_e 
    use gb 
	implicit none

	integer :: l
	     
    do
		call pick_element(l) 
		if(abort) exit 

        if (l.gt.0) then 
            call e_toggle(l) 
        endif 

    end do 

end subroutine tog_e                                                                
!----------------------------------------------------------------------
subroutine tog_e_circ 
    use gb 
	implicit none

	integer :: l
	real :: r, dist
	     
    logical :: right 
    real(dr) xm,ym,xm2,ym2 
    real(dr) xc,yc 

	do
		call rubber_circle(xm,ym,xm2,ym2,r,right,'ecirc.mse') 
		if(right) exit
		 
		do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			call find_centroid(l,xc,yc) 
			if(plan_view)then 
				dist=sqrt((xm-xc)**2+(ym-yc)**2) 
			else 
				dist=sqrt((xm-xc)**2+((ym-yc)*xy_ratio)**2) 
			endif 
			if (dist.LT.r) then 
				call e_toggle(l) 
			endif 
		end do 

	end do

end subroutine tog_e_circ                                                           
!----------------------------------------------------------------------
subroutine tog_e_rect 
    use gb 
	implicit none
	     
	integer :: j, l, n, p
	real :: f 

    real bxr(5),byr(5) 
    logical :: right 
    real(dr) xm,ym,xm2,ym2 
    real(dr) xc,yc 

	do
		call rubber_box(xm,ym,xm2,ym2,right,'erect.mse') 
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
        do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            call find_centroid(l,xc,yc) 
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
                call e_toggle(l) 
            endif 
        end do 
    end do

end subroutine tog_e_rect                                                           
!----------------------------------------------------------------------
subroutine tog_e_area 
    use gb 
	implicit none

	integer :: l,i
	     
    do
		call pick_element(l) 
		if(abort) exit 

        if (l.gt.0) then 
			do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
				if (el_area(i).eq.el_area(l)) then 
					call e_toggle(i) 
				endif 
			end do 
        endif 

    end do 

end subroutine tog_e_area    
!----------------------------------------------------------------------
subroutine tog_e_by_value 
    use gb 
	implicit none
	     
	integer :: i 
	real :: const 

    character*28 prompt 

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
	call vmenu(option_list,3,nwx,nwy,'Toggle elements if value is ','tog_eval.mnu',iopt) !fred help file out of date
	select case(iopt)
	case (99)  ! user escaped from menu
		return
	case (1)
		do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			if(eprop(i).gt.const) call e_toggle(i) 
		end do 
	case (2)
		do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			if(eprop(i).lt.const) call e_toggle(i) 
		end do 
	case (3)
		do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			if(eprop(i).eq.const) call e_toggle(i) 
		end do 
	end select

end subroutine tog_e_by_value                                                       
!----------------------------------------------------------------------
subroutine tog_e_by_n_value 
    use gb 
	implicit none
	     
	integer :: i 
	real :: const 

    character*28 prompt 


    const=nprop(1) 
    prompt='Constant to use for test: ' 
    call get_value(prompt,const,frmt(nfrmt_np)) 
    if(abort) return 
     
	do  i=1,ne 
		if(nprop(in(i,1)).eq.const .or. nprop(in(i,2)).eq.const .or.nprop(in(i,3)).eq.const) call e_toggle(i) 
	end do 

end subroutine tog_e_by_n_value                                                       
!----------------------------------------------------------------------
subroutine tog_e_flip 
    use gb 
	implicit none

	integer :: i

	do i=1,ne
		call toggle(elem(i),chosen) 
        if (check(elem(i),chosen)) then 
            call draw_filled_element(i,.true.,sn_sz) 
        else 
            call draw_filled_element(i,.false.,sn_sz) 
        endif 
	end do

end subroutine tog_e_flip                                                            
!----------------------------------------------------------------------
subroutine tog_e_clr 
    use gb 
	implicit none

	integer :: i
	     
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(elem(i),chosen)) then 
            call clear(elem(i),chosen) 
            call draw_filled_element(i,check(elem(i),chosen),sn_sz) 
        endif 
    end do 

end subroutine tog_e_clr                                                            
!----------------------------------------------------------------------
subroutine tog_e_within_ovr 
    use gb 
	implicit none

	integer :: i

    real(dr) :: xc,yc 
    real(dr) :: xc2,yc2 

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


    if(.not.rect_mesh) then
		do i=1,ne
			call find_centroid(i,xc,yc) 
			if(in_poly(npoly,xpoly,ypoly,xc,yc)) then
				call e_toggle(i) 
			endif
		end do
	else
		do i=1,ne,2
			call find_centroid(i,xc,yc) 
			call find_centroid(i+1,xc2,yc2)
			xc=(xc+xc2)/2.0d0 
			yc=(yc+yc2)/2.0d0 
			if(in_poly(npoly,xpoly,ypoly,xc,yc)) then
				call e_toggle(i) 
				call e_toggle(i+1) 
			endif
		end do
	endif

end subroutine tog_e_within_ovr                                                   
!----------------------------------------------------------------------
subroutine tog_e_intersect_ovr
    use gb 
	implicit none

	integer :: i

    logical :: intersect_polyline 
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


    if(.not.rect_mesh) then
		do i=1,ne
			! side 1
			if(intersect_polyline(npoly,xpoly,ypoly,x(in(i,1)),y(in(i,1)),x(in(i,2)),y(in(i,2)))) then
				call e_toggle(i) 
				cycle
			endif

			! side 2
			if(intersect_polyline(npoly,xpoly,ypoly,x(in(i,1)),y(in(i,1)),x(in(i,3)),y(in(i,3)))) then
				call e_toggle(i) 
				cycle
			endif
			
			! side 3
			if(intersect_polyline(npoly,xpoly,ypoly,x(in(i,3)),y(in(i,3)),x(in(i,2)),y(in(i,2)))) then
				call e_toggle(i) 
				cycle
			endif
		end do
	else
		do i=1,ne,2
			! side 1
			if(intersect_polyline(npoly,xpoly,ypoly,x(in(i,1)),y(in(i,1)),x(in(i,2)),y(in(i,2)))) then
				call e_toggle(i) 
				call e_toggle(i+1) 
				cycle
			endif

			! side 2
			if(intersect_polyline(npoly,xpoly,ypoly,x(in(i+1,1)),y(in(i+1,1)),x(in(i+1,2)),y(in(i+1,2)))) then
				call e_toggle(i) 
				call e_toggle(i+1) 
				cycle
			endif
			
			! side 3
			if(intersect_polyline(npoly,xpoly,ypoly,x(in(i+1,2)),y(in(i+1,2)),x(in(i+1,3)),y(in(i+1,3)))) then
				call e_toggle(i) 
				call e_toggle(i+1) 
				cycle
			endif

			! side 4
			if(intersect_polyline(npoly,xpoly,ypoly,x(in(i,3)),y(in(i,3)),x(in(i,1)),y(in(i,1)))) then
				call e_toggle(i) 
				call e_toggle(i+1) 
				cycle
			endif
		end do
	endif

end subroutine tog_e_intersect_ovr                                                   
!----------------------------------------------------------------------
subroutine tog_e_within_gen 
    use gb 
	implicit none

	integer :: i

    real(dr) :: xc,yc 
    real(dr) :: xc2,yc2 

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


    if(.not.rect_mesh) then
		do i=1,ne
			call find_centroid(i,xc,yc) 
			if(in_poly(npoly,xpoly,ypoly,xc,yc)) then
				call e_toggle(i) 
			endif
		end do
	else
		do i=1,ne,2
			call find_centroid(i,xc,yc) 
			call find_centroid(i+1,xc2,yc2)
			xc=(xc+xc2)/2.0d0 
			yc=(yc+yc2)/2.0d0 
			if(in_poly(npoly,xpoly,ypoly,xc,yc)) then
				call e_toggle(i) 
				call e_toggle(i+1) 
			endif
		end do
	endif



end subroutine tog_e_within_gen                                                   
!----------------------------------------------------------------------
subroutine tog_e_within_raster 
    use gb 
	implicit none

	integer :: i, j, k
	logical :: foundx, foundy
	logical :: keep, keep2
	real :: y1, y2, y3, y4

	if(.not. have_raster) then
		call read_raster
	endif	 

	! flag nodes if in raster cell with no missing values
	call tog_n_clr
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
				call set(node(i),chosen) 
			endif
        endif 
         
    end do 


    if(.not.rect_mesh) then
		do i=1,ne
			keep=.true.
			do j=1,3
				if(.not. check(node(in(i,j)),chosen))  then
					keep=.false.
					exit
				endif
			end do
			if(keep) then
				call e_toggle(i)
			endif
		end do
	else
		do i=1,ne,2
			keep=.true.
			do j=1,3
				if(.not. check(node(in(i,j)),chosen))  then
					keep=.false.
					exit
				endif
			end do
			keep2=.true.
			do j=1,3
				if(.not. check(node(in(i+1,j)),chosen))  then
					keep2=.false.
					exit
				endif
			end do

			if(keep .and. keep2) then
				call e_toggle(i)
				call e_toggle(i+1)
			endif
		end do
	endif

end subroutine tog_e_within_raster                                                         
!----------------------------------------------------------------------
subroutine refine_chosen(noisy) 
    use gb 
	implicit none

	integer :: i, l, nil, nnn, nne
	     
    integer nnl(4*nn) !fred allocate
    logical :: noisy 
     
    if(noisy) then 
        call range_error(  & 
        'You may want to back up your grid and all ',  & 
        'associated data files before refining.',  & 
        ' ') 
        if(.not. yesno('Refine anyway? ',2)) return 
    endif 
     
    do  i=1,nn*4                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
        nnl(i)=0 
    end do 
    nil=0 
    nnn=nn 
    nne=ne 

    call gb_message('Refine chosen elements...')
    do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if (check(elem(l),chosen)) then 
            call refine_element(l,.true.,nil,nnn,nne,nnl) 
        endif 
        call gb_progress(int(real(l)/real(ne)*100)) 
    end do 
	call gb_message_close
    if (nnn.gt.nn) then 
		do 
			sn=nnn 
			call gb_message('Refine elements with 2 new nodes...')
			do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
				if (.not. check(elem(l),chosen)) then 
					call check_two(l,nil,nnn,nne,nnl) 
				endif 
				call gb_progress(int(real(l)/real(ne)*100)) 
			end do 
			call gb_message_close
			if(nnn <= sn) exit 
		end do
		call gb_message('Split elements with 1 new node...')
        do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            if (.not. check(elem(l),chosen)) then 
                call check_one(l,nil,nne,nnl) 
            endif 
			call gb_progress(int(real(l)/real(ne)*100)) 
        end do 
		call gb_message_close
    endif 
    if(noisy) then 
        call range_error(  & 
        'Data files are no longer compatible with grid. ',  & 
        'If you want to keep them, do not overwrite grid',  & 
        'when exiting program (ie. abort grid refinement).') 
    endif 
    nn=nnn 
    ne=nne 
    call calc_bandwidth 
    recalc_segs=.true. 
    recalc_nicon=.true. 
    saved=.false. 

end subroutine refine_chosen                                                        
!----------------------------------------------------------------------
subroutine refine_element(l,set_chosen,nil,nnn,nne,nnl) 
    !     ' check each side to see if node already exists
    use gb 
	implicit none

	integer :: l, nil, nnn, nne, i1, i2, i3, n1, n2, n3
	     
    integer nnl(4*nn) 
    integer :: n_temp, e_temp 
    logical set_chosen 
    !
    i1=in(l,1) 
    i2=in(l,2) 
    i3=in(l,3) 
    call check_exist(i1,i2,n1,nnn,nil,nnl) 
    call check_exist(i2,i3,n2,nnn,nil,nnl) 
    call check_exist(i3,i1,n3,nnn,nil,nnl) 
    n_temp=in(l,2) 
    e_temp=el_area(l) 
    call add_element(nne,n_temp,n2,n1,e_temp) 
    if (set_chosen) then 
        call set(elem(nne),chosen) 
    endif 
    n_temp=in(l,3) 
    call add_element(nne,n_temp,n3,n2,e_temp) 
    if (set_chosen) then 
        call set(elem(nne),chosen) 
    endif 
    call add_element(nne,n1,n2,n3,e_temp) 
    if (set_chosen) then 
        call set(elem(nne),chosen) 
    endif 
    in(l,2)=n1 
    in(l,3)=n3 

end subroutine refine_element                                                       
!----------------------------------------------------------------------
subroutine check_exist(i1,i2,ninc,nnn,nil,nnl) 
    use gb 
	implicit none

	integer :: i, i1, i2, ninc, nnn, nil
	     
    logical node_exists 
    integer nnl(4*nn) 
    real(dr) :: xm 
    real(dr) :: ym 

    xm=0.5*x(i1)+0.5*x(i2) 
    ym=0.5*y(i1)+0.5*y(i2) 
    node_exists=.false. 
    
	if (nil.gt.0)then 
        do i=1,nil 
			if (abs(xm-x(nnl(i))).lt.1.e-5) then 
				if(abs(ym-y(nnl(i))).lt.1.e-5) then 
					node_exists=.true. 
					ninc=nnl(i) 
					call delete_nnl(nnl,i,nil) 
					nil=nil-1
					return 
				endif 
			endif 
		end do
    endif 
    
	if (.not. node_exists) then 
        call new_node(nnn,xm,ym) 
        call update_bnodes(i1,i2,nnn) 
        nil=nil+1 
        nnl(nil)=nnn 
        ninc=nnn 
    endif 

end subroutine check_exist                                                          
!----------------------------------------------------------------------
subroutine delete_nnl(nnl,i,nil) 
    use gb 
	implicit none

	integer :: i, j, nil
	     
    integer nnl(4*nn) 
    do  j=i,nil-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
        nnl(j)=nnl(j+1) 
    end do 

end subroutine delete_nnl                                                           
!----------------------------------------------------------------------
subroutine show_e_chosen 
    use gb 
	implicit none
	     
	integer :: i

    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if (check(elem(i),chosen)) then 
            call draw_filled_element(i,.true.,sn_sz) 
        else 
            call draw_filled_element(i,.false.,sn_sz) 
        endif 
    end do 

end subroutine show_e_chosen                                                        
!----------------------------------------------------------------------
subroutine check_two(l,nil,nnn,nne,nnl) 
    !     ' check each side to see if node already exists
    use gb 
	implicit none

	integer :: i, l, new_node, nil, nnn, nne
	     
    integer nnl(4*nn) 
    real(dr) :: x1,y1,x2,y2,x3,y3 
    !
    new_node=0 
    x1=0.5*x(in(l,1))+0.5*x(in(l,2)) 
    y1=0.5*y(in(l,1))+0.5*y(in(l,2)) 
    x2=0.5*x(in(l,2))+0.5*x(in(l,3)) 
    y2=0.5*y(in(l,2))+0.5*y(in(l,3)) 
    x3=0.5*x(in(l,3))+0.5*x(in(l,1)) 
    y3=0.5*y(in(l,3))+0.5*y(in(l,1)) 
    
	do i=1,nil 
		if (abs(x1-x(nnl(i))).lt.1.e-5) then 
			if(abs(y1-y(nnl(i))).lt.1.e-5) then 
				new_node=new_node+1 
			endif 
		endif 
		if (abs(x2-x(nnl(i))).lt.1.e-5) then 
			if(abs(y2-y(nnl(i))).lt.1.e-5) then 
				new_node=new_node+1 
			endif 
		endif 
		if (abs(x3-x(nnl(i))).lt.1.e-5) then 
			if(abs(y3-y(nnl(i))).lt.1.e-5) then 
				new_node=new_node+1 
			endif 
		endif 
		if(new_node > 1) then 
	        call refine_element(l,.false.,nil,nnn,nne,nnl) 
			exit
		end if
	end do

end subroutine check_two                                                            
!----------------------------------------------------------------------
subroutine check_one(l,nil,nne,nnl) 
    !     ' check each side to see if node already exists
    use gb 
	implicit none
	     
    integer :: i, l, nil, nne, n1
	integer nnl(4*nn) 
    real(dr) :: x1,y1,x2,y2,x3,y3 

    x1=0.5*x(in(l,1))+0.5*x(in(l,2)) 
    y1=0.5*y(in(l,1))+0.5*y(in(l,2)) 
    x2=0.5*x(in(l,2))+0.5*x(in(l,3)) 
    y2=0.5*y(in(l,2))+0.5*y(in(l,3)) 
    x3=0.5*x(in(l,3))+0.5*x(in(l,1)) 
    y3=0.5*y(in(l,3))+0.5*y(in(l,1)) 
    
	do i=1,nil 
		if (abs(x1-x(nnl(i))).lt.1.e-5) then 
			if(abs(y1-y(nnl(i))).lt.1.e-5) then 
				n1=nnl(i) 
				call add_element(nne,n1,in(l,2),in(l,3),el_area(l)) 
				in(l,2)=n1 
				exit 
			endif 
		endif 
		if (abs(x2-x(nnl(i))).lt.1.e-5) then 
			if(abs(y2-y(nnl(i))).lt.1.e-5) then 
				n1=nnl(i) 
				call add_element(nne,n1,in(l,3),in(l,1),el_area(l)) 
				in(l,3)=n1 
				exit 
			endif 
		endif 
		if (abs(x3-x(nnl(i))).lt.1.e-5) then 
			if(abs(y3-y(nnl(i))).lt.1.e-5) then 
				n1=nnl(i) 
				call add_element(nne,n1,in(l,2),in(l,3),el_area(l)) 
				in(l,3)=n1 
				exit 
			endif 
		endif 
	end do

end subroutine check_one                                                            
!----------------------------------------------------------------------
subroutine plot_elsh 
    use gb 
	implicit none

	integer :: l, j 
	     
    real(dr) xsh(3),ysh(3),xc,yc 
    !
    call IGrColourN(ncol_el) 
    do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        call find_centroid(l,xc,yc) 
        DO  j=1,3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         
            xsh(j)=0.2*xc+0.8*x(in(l,j)) 
            ysh(j)=0.2*yc+0.8*y(in(l,j)) 
        end do 
        call IGrMoveTo(sngl(xsh(1)),sngl(ysh(1))) 
        call IMouseCursorHide 
        call IGrLineTo(sngl(xsh(2)),sngl(ysh(2))) 
        call IGrLineTo(sngl(xsh(3)),sngl(ysh(3))) 
        call IGrLineTo(sngl(xsh(1)),sngl(ysh(1))) 
    end do 

end subroutine plot_elsh                                                            
!----------------------------------------------------------------------
subroutine plot_elnm 
    use gb 
	implicit none
	     
	integer :: l, nstrt 

    character*5 nel 
    real(dr) :: xc,yc 
    real(dr) :: xc2,yc2 
    !
    call IGrColourN(ncol_elnm) 
    call IGrCharJustify('c') 
    call IGrCharSize(cx*propl_sz,cy*propl_sz) 

	if(.not. rect_mesh) then
		do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
			call find_centroid(l,xc,yc) 
			call IntegerToString(l,nel,'(i5)') 
			nstrt=ILocateChar(nel) 
			call IMouseCursorHide 
			call IGrCharOut(sngl(xc),sngl(yc),nel(nstrt:)) 
		end do 
	else
		do  l=1,ne,2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
			call find_centroid(l,xc,yc) 
			call find_centroid(l+1,xc2,yc2) 
			xc=(xc+xc2)/2.0d0
			yc=(yc+yc2)/2.0d0
			call IntegerToString((l+1)/2,nel,'(i5)') 
			nstrt=ILocateChar(nel) 
			call IMouseCursorHide 
			call IGrCharOut(sngl(xc),sngl(yc),nel(nstrt:)) 
		end do 
	endif

end subroutine plot_elnm                                                            
!----------------------------------------------------------------------
subroutine find_centroid(l,xc,yc) 
    use gb 
	implicit none
	     
	integer :: l

    real(dr) xc,yc 
    xc=(x(in(l,1))+x(in(l,2))+x(in(l,3)))/3.0 
    yc=(y(in(l,1))+y(in(l,2))+y(in(l,3)))/3.0 
    return 
end subroutine find_centroid                                                        
!----------------------------------------------------------------------
subroutine pick_element(p_el) 
    use gb 
	implicit none
	     
    integer :: p_el 
    logical :: right 
    real(dr) xm,ym 
    !
    abort=.false. 
    call mouse_show_read(xm,ym,right,'epick.mse') 
    if(right) abort=.true. 
    call find_element(xm,ym,p_el) 

end subroutine pick_element                                                         
!----------------------------------------------------------------------
subroutine show_element_mouse 
    use gb 
	implicit none
	     
	integer :: l

    logical :: right 
    real(dr) xm,ym 
     
    call InPopup('ON') 
    call IGrCharSize(.4,.4)
	do  
		call mouse_show_read(xm,ym,right,'eshow.mse') 
		if(right) exit 
		call find_element(xm,ym,l) 
		if (l.gt.0) then 
			call draw_filled_element(l,.true.,sn_sz) 
			call show_element(l) 
		endif 
		call IGrPlotMode('N') 
		call IWinClose(1) 
    end do 

end subroutine show_element_mouse                                                   
!----------------------------------------------------------------------
subroutine show_element(l) 
    use gb 
	implicit none
	     
	integer :: l, i1, i2, i3, i4 

	if(.not. rect_mesh) then
		call mess_laf 
		call IWinOpen(999,1,48,7) 
		call IWinOutStringXY(2,1,'ELEMENT:') 
		call IWinOutIntegerXY(10,1,l,5) 
		call IWinOutStringXY(15,1,' in Zone # ') 
		call IWinOutIntegerXY(26,1,el_area(l),5) 
		i1=in(l,1) 
		i2=in(l,2) 
		i3=in(l,3) 
		call IWinOutStringXY(2,2,'Node #        X-coord         Y-coord ') 
		call IWinOutIntegerXY(2,3,in(l,1),5) 
		call IWinOutDoubleXY(8,3,x(i1),frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(28,3,y(i1),frmt(nfrmt_gen)) 
		!
		call IWinOutIntegerXY(2,4,in(l,2),5) 
		call IWinOutDoubleXY(8,4,x(i2),frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(28,4,y(i2),frmt(nfrmt_gen)) 
		!
		call IWinOutIntegerXY(2,5,in(l,3),5) 
		call IWinOutDoubleXY(8,5,x(i3),frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(28,5,y(i3),frmt(nfrmt_gen)) 
		!
		call IWinOutStringXY(2,6,'Property: ') 
		call IWinOutRealXY(12,6,eprop(l),frmt(nfrmt_ep)) 
		call IWinOutCentre(7,'Press any key to continue') 
		call key_pause 
	else
		call mess_laf 
		call IWinOpen(999,1,48,8) 
		call IWinOutStringXY(2,1,'ELEMENT:')
		if(mod(l,2)==0) l=l-1 
		call IWinOutIntegerXY(10,1,(l+1)/2,5) 
		call IWinOutStringXY(15,1,' in Zone # ') 
		call IWinOutIntegerXY(26,1,el_area(l),5) 
		i1=in(l,1) 
		i2=in(l,2) 
		i3=in(l+1,2) 
		i4=in(l+1,3) 
		call IWinOutStringXY(2,2,'Node #        X-coord         Y-coord ') 
		call IWinOutIntegerXY(2,3,in(l,1),5) 
		call IWinOutDoubleXY(8,3,x(i1),frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(28,3,y(i1),frmt(nfrmt_gen)) 
		!
		call IWinOutIntegerXY(2,4,in(l,2),5) 
		call IWinOutDoubleXY(8,4,x(i2),frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(28,4,y(i2),frmt(nfrmt_gen)) 
		!
		call IWinOutIntegerXY(2,5,in(l+1,2),5) 
		call IWinOutDoubleXY(8,5,x(i3),frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(28,5,y(i3),frmt(nfrmt_gen)) 
		!
		call IWinOutIntegerXY(2,6,in(l+1,3),5) 
		call IWinOutDoubleXY(8,6,x(i3),frmt(nfrmt_gen)) 
		call IWinOutDoubleXY(28,6,y(i3),frmt(nfrmt_gen)) 
		!
		call IWinOutStringXY(2,7,'Property: ') 
		call IWinOutRealXY(12,7,eprop(l),frmt(nfrmt_ep)) 
		call IWinOutCentre(8,'Press any key to continue') 
		call key_pause 
	endif

end subroutine show_element                                                         
!----------------------------------------------------------------------
subroutine show_element_keyboard 
    use gb 
	implicit none
    save nel

	integer :: nel
	     
    call InPopup('on') 
    call IGrCharSize(.4,.4) 

    do
		call el_input(nel) 
		if(abort) exit
    
		call draw_filled_element(nel,.true.,sn_sz) 
		call show_element(nel) 
    
		call IGrPlotMode('N') 
		call IWinClose(1) 
	end do

end subroutine show_element_keyboard                                                
!----------------------------------------------------------------------
subroutine p_el_summary 
    use gb 
	implicit none
	     
	integer :: l, nch_el, i1, i2, i3
	real :: det, ch_area

    CHARACTER*80 label1 
    real bb(3) 
    !
    ch_area=0 
    nch_el=0 
    do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(elem(l),chosen)) then 
            nch_el=nch_el+1 
            i1=in(l,1) 
            i2=in(l,2) 
            i3=in(l,3) 
            BB(1) = Y(i2)-Y(i3) 
            BB(2) = Y(i3)-Y(i1) 
            BB(3) = Y(i1)-Y(i2) 
            DET=(BB(1)*X(i1)+BB(2)*X(i2)+BB(3)*X(i3))/2. 
            ch_area=ch_area+det 
        endif 
    end do 
    write(label1,2) ch_area,nch_el 
    2     format(' Chosen area is ',1pg15.5,' in ',i7,' elements') 
    call mess_wait(Label1) 

end subroutine p_el_summary                                                         
!----------------------------------------------------------------------
subroutine colfil_e_values 
    use gb 
	implicit none
	     
	integer :: i, i1, i2, i3 
	real :: x1, x2, x3
	real :: y1, y2, y3

    call col_num(0.,1.,ecfill_tot) 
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
        if(cbin(i).gt.ecfill_tot) then 
            call IGrColourN(black) 
        else 
            call IGrColourN(cm(cbin(i))) 
        endif 
        call IGrTriangle(x1,y1,x2,y2,x3,y3) 
    end do 
    !
    return 
end subroutine colfil_e_values                                                      
!----------------------------------------------------------------------
subroutine contour_e_values(prop,cmin,cmax,cint) 
    use gb 
	implicit none
	     
	integer :: i, j, ncol_tot_orig 
	real :: cmin, cmax, cint

    real etprop(max(nn,ne)), prop(max(nn,ne)) 
    integer :: ncount(nn) 
     
    !     form nodal value array etprop from element values.
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        etprop(i)=0.0 
        ncount(i)=0 
    end do 
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        do  j=1,3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         
            etprop(in(i,j))=etprop(in(i,j))+prop(i) 
            ncount(in(i,j))=ncount(in(i,j))+1 
        end do 
    end do 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        etprop(i)=etprop(i)/ncount(i) 
    end do 
    !
    ncol_tot_orig=ncol_tot 
    ncol_tot=ecol_tot 
    call contour_n_values(etprop,cmin,cmax,cint) !,ncol_tot)
    ncol_tot=ncol_tot_orig 

end subroutine contour_e_values                                                     
!----------------------------------------------------------------------
subroutine colcon_e_values(prop,cmin,cmax,ncol_total) 
    use gb 
	implicit none

	integer :: i, j, ncol_total
	real :: cmin, cmax
	     
    real etprop(ne), prop(ne) 
     
    call IGrFillPattern(4,0,0) 
     
    if(recalc_nicon) call node_connections 
     
    !     form nodal value array etprop from element values.
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        etprop(i)=0.0 
        nicon(i)=0 
    end do 
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        do  j=1,3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         
            etprop(in(i,j))=etprop(in(i,j))+prop(i) 
            nicon(in(i,j))=nicon(in(i,j))+1 
        end do 
    end do 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        etprop(i)=etprop(i)/nicon(i) 
    end do 
     
    call col_num(cmin,cmax,ncol_total) 
     
    call colcon_n_values(etprop,cmin_e,cmax_e,cint_e) 
     
    return 
end subroutine colcon_e_values                                                      
!----------------------------------------------------------------------
subroutine count_e_chosen(num) 
    use gb 
	implicit none

	integer :: i, num
	     
    num=0 
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(check(elem(i),chosen)) then 
            num=num+1 
        endif 
    end do 

end subroutine count_e_chosen                                                       
!----------------------------------------------------------------------
function deg(angle) 
    use gb 
	implicit none

	real :: deg, angle
	     
    deg=angle*180./pi 

end function deg                                                                    
!----------------------------------------------------------------------
subroutine find_element(xm,ym,p_el) 
    use gb 
	implicit none

	integer :: i
	real :: f1, f2, f3

	     
    integer p_el 
    real(dr) xm,ym 

    p_el=-1 

    do i=1,ne 
		f1=(ym-y(in(i,1)))*(x(in(i,2))-x(in(i,1))) - (xm-x(in(i,1)))*(y(in(i,2))-y(in(i,1))) 
		if (f1.gt.0.0) then 
			f2=(ym-y(in(i,2)))*(x(in(i,3))-x(in(i,2))) - (xm-x(in(i,2)))*(y(in(i,3))-y(in(i,2))) 
			if (f2.gt.0.0) then 
				f3=(ym-y(in(i,3)))*(x(in(i,1))-x(in(i,3))) - (xm-x(in(i,3)))*(y(in(i,1))-y(in(i,3))) 
				if (f3.gt.0.0) then 
					p_el=i
					return 
				endif 
			endif 
		endif 
	end do

end subroutine find_element                                                         
!----------------------------------------------------------------------
subroutine plot_element(i,ncol) 
    use gb 
	implicit none

	integer :: ncol, i
	     
	if(.not. rect_mesh) then
		call IGrColourN(ncol) 
		call IMouseCursorHide 
		call IGrMoveTo(sngl(x(in(i,1))),sngl(y(in(i,1)))) 
		call IGrLineTo(sngl(x(in(i,2))),sngl(y(in(i,2)))) 
		call IGrLineTo(sngl(x(in(i,3))),sngl(y(in(i,3)))) 
		call IGrLineTo(sngl(x(in(i,1))),sngl(y(in(i,1)))) 
	else
	    if(mod(i,2) == 0) then
			call IGrColourN(ncol) 
			call IMouseCursorHide 
			call IGrMoveTo(sngl(x(in(i-1,1))),sngl(y(in(i-1,1)))) 
			call IGrLineTo(sngl(x(in(i-1,2))),sngl(y(in(i-1,2)))) 
			call IGrLineTo(sngl(x(in(i,2))),sngl(y(in(i,2)))) 
			call IGrLineTo(sngl(x(in(i,3))),sngl(y(in(i,3)))) 
			call IGrLineTo(sngl(x(in(i-1,1))),sngl(y(in(i-1,1)))) 
		endif
	end if

end subroutine plot_element                                                         
!----------------------------------------------------------------------
subroutine krig_e_menu 
    use gb 
	implicit none
	     
    logical same 

	integer :: iopt
	character(12) :: option_list(5)
	option_list=(/	'Field data', &
					'Go', &
					'Result', &
					'Error', &
					'Drift' &
				/) 

    title(2)='Krigeing' 

	iopt=1
	do
		call vmenu(option_list,5,nwx,nwy,'Krige Elements','krig.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call field_menu 
		case (2) 
			call krig_e_chosen 
			same=.false. 
		case (3) 
			title(2)='Kriged elemental function' 
			call cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot,do_econtours,do_ecolours) 
			if(abort) cycle 
			call do_screen_plot 
		case (4) 
			title(2)='Standard error of estimates' 
			plt_stderr=.true. 
			call cont_params(stderr,ne,cmin_s,cmax_s,cint_s,ecol_tot,do_econtours,do_ecolours) 
			if(abort) cycle 
			call do_screen_plot 
		case (5) 
			if(do_drift) then 
				title(2)='Kriged drift ' 
				plt_drift=.true. 
				call cont_params(drift,ne,cmin_d,cmax_d,cint_d,ecol_tot,do_econtours,do_ecolours) 
				if(abort) cycle 
				call do_screen_plot 
			endif
		end select
	end do	 

    plt_drift=.false. 
    plt_stderr=.false. 

end subroutine krig_e_menu                                                          
!----------------------------------------------------------------------
subroutine krig_e_chosen 
    use gb 
	implicit none

	integer :: k, num, ntim
    real :: time_begin, time_end 
	     
    real(dr) xc,yc 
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
    call count_e_chosen(num) 
	if(num < ne) then
	    call warn_wait('Warning: Currently, not all elements are chosen') 
	endif


    call cpu_time(time_begin) 
    !
    !     Krig value for chosen elements
    call gb_message('Kriging chosen elements...') 
    do  k=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(check(elem(k),chosen)) then 
            call find_centroid(k,xc,yc) 
            call krig_point(xc,yc,eprop(k),stderr(k),drift(k),  & 
            residual(k)) 
        endif 
        call gb_progress(int(real(k)/real(ne)*100)) 
    end do 
    call cpu_time(time_end) 
    ntim=nint(time_end-time_begin) 
    call IWinOutStringXY(1,1,'Time to Krig chosen elements (seconds): ') 
    call IWinOutIntegerXY(40,1,ntim,10) 
	call gb_message_close

    if(cint_e.lt.1.e-20) then 
        call set_cont_params(eprop,ne,cmin_e,cmax_e,cint_e,ecol_tot) 
    endif 

end subroutine krig_e_chosen                                                        
!----------------------------------------------------------------------
subroutine el_input(nel) 
    use gb 
	implicit none
	     
    integer :: nel
	integer :: kexit
	
	external elnum_form_chk 
    !
    abort=.false. 
    call form_laf 
    !
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,7) 
    call IFormLoad('w',formdir(:frmlen)//'elnum.ifd',-1) 
    !
    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutInteger(501,nel) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,elnum_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('el_num.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IWinClose(1) 
			call IFormGetInteger(501,nel) 
			exit
		end select
	end do

end subroutine el_input                                                             
!----------------------------------------------------------------------
subroutine elnum_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: nel, ifield,iexitk
	     
    select case (ifield)
	case (501)  
        call IFormGetInteger(501,nel) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(nel.lt.1) then 
            call warn_wait  & 
            ('Element number < 1 ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(nel.gt.ne) then 
            call warn_wait  & 
            ('Element number > ne ... will mod(input,ne)') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,mod(nel,ne)) 
        endif 
    end select

end subroutine elnum_form_chk                                                       
!----------------------------------------------------------------------
subroutine element_maximum_angle 
    use gb 
	implicit none

	integer :: i
	real(dr) :: x1, x2, x3
	real(dr) :: y1, y2, y3
	real(dr) :: a1, a2, a3
     
    !     calculate area of circle through point u,v equidistant from nodes
    !     1, 2 and 3.  As triangle approaches an equilateral one the ratio of
    !     area of triangle to area of circle approaches .735105193
     
    do i=1,ne 
        x1=x(in(i,1)) 
        y1=y(in(i,1)) 
        x2=x(in(i,2)) 
        y2=y(in(i,2)) 
        x3=x(in(i,3)) 
        y3=y(in(i,3)) 
		call int_angle(x1,y1,x2,y2,x3,y3,a2)
		call int_angle(x2,y2,x3,y3,x1,y1,a3)
		call int_angle(x3,y3,x1,y1,x2,y2,a1)
        eprop(i)=max(a1,a2,a3) ! normalized measure of skinniness
    end do 

end subroutine element_maximum_angle                                                       
!----------------------------------------------------------------------
subroutine measure_skinny 
    use gb 
	implicit none

	integer :: i
	real :: x1, x2, x3
	real :: y1, y2, y3
	real :: t1, t2, t3, t4, t5, u, v, r
	real :: acirc, b2, b3, atri
     
    !     calculate area of circle through point u,v equidistant from nodes
    !     1, 2 and 3.  As triangle approaches an equilateral one the ratio of
    !     area of triangle to area of circle approaches .735105193
     
    do i=1,ne 
        x1=x(in(i,1)) 
        y1=y(in(i,1)) 
        x2=x(in(i,2))-x1 ! translate x1, y1 to origin
        y2=y(in(i,2))-y1 
        x3=x(in(i,3))-x1 
        y3=y(in(i,3))-y1 
        t1=x2/2. 
        t2=(x3**2*y2**2)/(2.*y3*x2) 
        t3=(y3*y2**2)/(2.*x2) 
        t4=(y2**2)/(2.*x2) 
        t5=1.-(x3*y2**2)/(x2*y3) 
        u=(t1-t2-t3+t4)/t5 
        v=(-2.*u*x3+x3**2+y3**2)/(2.*y3) 
        r=sqrt(u**2+v**2) 
        acirc=pi*r**2 
        b2 = y3 
        b3 = -y2 
        atri=(b2*x2+b3*x3)/2. 
        eprop(i)=atri/acirc ! normalized measure of skinniness
    end do 

end subroutine measure_skinny                                                       
!----------------------------------------------------------------------
subroutine sechos_gms_quads 
    use gb 
	implicit none
	     
    integer :: i
    logical togon(ne) 
    !
    !     Assumes triangles 1,2 form a rectangle then 3,4 etc.
     
    ofile=cur_prefix(:flen)//'.np_ech_as_quads.'//cur_ech_name 
    open(98,file=ofile,status='unknown', form='unformatted') 
     
    do i=1,ne,2 
        if(check(elem(i),chosen)) then 
            togon(i)=.true. 
        else 
            togon(i)=.false. 
        endif 
    end do 
     
    write(98) cur_ech_name 
    write(98) (togon(i),i=1,ne,2) 
     
    close(98) 
    call IWinClose(1) 

end subroutine sechos_gms_quads                                                     
