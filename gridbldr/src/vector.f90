!----------------------------------------------------------------------
subroutine vector_menu 
	use gb 
	implicit none

	integer :: inopt, my_IMenuTwo
	logical same 
	
	integer :: iopt
	character(13) :: option_list(5)
	option_list=(/	'Info',  & 
					'Edit',  & 
					'Legend',  & 
					'Get vectors',  & 
					'Save vectors' &
				 /) 

	same=.true. 
	iopt=1
	do
		call vmenu(option_list,5,nwx,nwy,'Vectors','vector.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			if (do_evectors) then 
				inopt=my_IMenuTwo('Mouse','Keyboard','Input how? ',1,1) 
				if(inopt.eq.1) then 
					call show_evec_mouse(vsc_e,asc_e) 
				else 
					call show_evec_keyboard(vsc_e,asc_e) 
				endif 
			endif
		case (2) 
			call c_vec_form(nvx_e,nvy_e,vsc_e,asc_e) 
			same=.false. 
		case (3) 
			call c_rvec_form
			same=.false. 
		case (4) 
			call check_save_vec(same) 
			call read_evec 
			if(abort) cycle
			do_evectors=.true. 
			do_evname=.true. 
			call c_vec_form(nvx_e,nvy_e,vsc_e,asc_e) 
			same=.true. 
		case (5) 
			if (do_evectors) then 
				call save_e_vec 
				same=.true.
			endif	 
		case (6) 
			call check_save_vec(same) 
			if(yesno('Darcy flux? ',1)) then
				call calc_vel(.true.) 
			else 
				call calc_vel(.false.) 
			endif 
			if(abort) cycle
			do_evectors=.true. 
			do_evname=.true. 
			call c_vec_form(nvx_e,nvy_e,vsc_e,asc_e) 
			same=.true. 
		end select 
	end do

	if(.not.same) call check_save_vec(same) 

end subroutine vector_menu                                                          
!----------------------------------------------------------------------
subroutine set_vec_params(vx,vy,np,nvx,nvy,vsc,asc) 
	use gb 
	implicit none

	integer :: i, np, nvx, nvy
	real :: vsmall, evel, vlsml_mod, vlmax_mod, vsc, asc
	real vx(ne),vy(ne) 

	!  set up and display default values
	vmax=-1.e20 
	vsmall=1.e20 
	vmin=1.e20 
	do  i=1,np                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
		evel=sqrt(vx(i)**2+vy(i)**2) 
		if(evel.gt.vmax) vmax=evel 
		if(evel.lt.vsmall .and. evel.gt.0.0) vsmall=evel 
		if(evel.lt.vmin) vmin=evel 
	end do 
	vlsml=log10(vsmall) 
	vlmax=log10(vmax) 
	vlsml_mod=mod(vlsml,1.0) 
	vlmax_mod=mod(vlmax,1.0) 
	if(abs(vlsml_mod).gt.0.0) vlsml=aint(vlsml)-1.0 
	if(abs(vlmax_mod).gt.0.0) vlmax=aint(vlmax)+1.0 
	if(vsc.lt.1.e-37) vsc=1.0 
	if(asc.lt.1.e-37) asc=1.0 
	if(vref.lt.1.e-37) vref=vmax 

	if(nvx.eq.0) nvx=30 
	if(nvy.eq.0) nvy=30 

end subroutine set_vec_params                                                       
!----------------------------------------------------------------------
subroutine e_vectors(nvx,nvy,vsc,asc) 
	use gb 
	implicit none

	integer :: l, nvx, nvy
	real :: vsc, asc

	logical do_vec 

	do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
		call check_evec_plot(nvx,nvy,l,do_vec) 
		if(do_vec) then 
			call e_vector(l,vsc,asc) 
		endif 
	end do 

end subroutine e_vectors                                                            
!----------------------------------------------------------------------
subroutine check_evec_plot(nvx,nvy,l,do_vec) 
	use gb 
	implicit none

	integer :: l, nvx, nvy
	real(dr) :: x1, x2, x3
	real(dr) :: y1, y2, y3
	real(dr) :: el_xmin, el_xmax
	real(dr) :: el_ymin, el_ymax
	real :: vxmin, vymin, vxmax, vymax, dx, dy, xcur, ycur
	real :: f1, f2, f3 

	logical do_vec 
	!
	x1=x(in(l,1)) 
	x2=x(in(l,2)) 
	x3=x(in(l,3)) 
	y1=y(in(l,1)) 
	y2=y(in(l,2)) 
	y3=y(in(l,3)) 
	el_xmin=min(x1,x2,x3) 
	el_xmax=max(x1,x2,x3) 
	el_ymin=min(y1,y2,y3) 
	el_ymax=max(y1,y2,y3) 
	!
	do_vec=.false. 
	vxmin=gxmin-(gxmax-gxmin)*sxmin/InfoScreen(4) 
	vymin=gymin-(gymax-gymin)*symin/InfoScreen(5) 
	vxmax=gxmax+(gxmax-gxmin)*(InfoScreen(4)-sxmax)/InfoScreen(4) 
	vymax=gymax+(gymax-gymin)*(InfoScreen(5)-symax)/InfoScreen(5) 
	dx=(vxmax-vxmin)/(nvx+1) 
	dy=(vymax-vymin)/(nvy+1) 
	do  xcur=vxmin,vxmax,dx                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          
		if(xcur.ge.el_xmin .and. xcur.le.el_xmax) then 
			do  ycur=vymin,vymax,dy                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          
				if(ycur.ge.el_ymin .and. ycur.le.el_ymax) then 
					f1=(ycur-y1)*(x2-x1)-(xcur-x1)*(y2-y1) 
					IF (f1.GT.0.0) THEN 
						f2=(ycur-y2)*(x3-x2)-(xcur-x2)*(y3-y2) 
						IF (f2.GT.0.0) THEN 
							f3=(ycur-y3)*(x1-x3)-(xcur-x3)*(y1-y3) 
							IF (f3.GT.0.0) THEN 
								do_vec=.TRUE. 
								exit 
							ENDIF 
						ENDIF 
					ENDIF 
				endif 
			end do 
		endif 
	end do 

end subroutine check_evec_plot                                                      
!----------------------------------------------------------------------
subroutine show_evec_mouse(vsc,asc) 
	use gb 
	implicit none

	integer :: l, nwin

	real :: vmag, vsc, asc

	character*20 fmt_str 
	logical :: right 
	real(dr) xm,ym 

	call InPopup('li') 
	call IGrCharSize(.4,.4) 
	nwin=0 
	outer: do
		CALL mouse_show_read(xm,ym,right,'evshow.mse') 
		call find_element(xm,ym,l) 
		inner: do 
			nwin=nwin+1 
			if (right) then 
				call IGrPlotMode('N') 
				exit outer 
			endif 
			if (l.gt.0) then 
				call IWinOpen(999,1,30,4) 
				call IWinOutStringXY(2,1,'ELEMENT:') 
				call IWinOutIntegerXY(10,1,l,5) 

				call IWinOutStringXY(2,2,'Vx: ') 
				call IWinOutStringXY(6,2,fmt_str(evx(l),nfrmt_evec)) 
				call IWinOutStringXY(2,3,'Vy: ') 
				call IWinOutStringXY(6,3,fmt_str(evy(l),nfrmt_evec)) 
				vmag=sqrt(evx(l)**2+evy(l)**2) 
				call IWinOutStringXY(2,4,'V : ') 
				call IWinOutStringXY(6,4,fmt_str(vmag,nfrmt_evec)) 

				call e_vector(l,vsc,asc) 
			endif 
			if(nwin.gt.18) then 
				call InPopup('li') 
				nwin=0 
				cycle inner
			endif 
		end do inner
	end do outer

end subroutine show_evec_mouse                                                      
!----------------------------------------------------------------------
subroutine show_evec_keyboard(vsc,asc) 
	use gb 
	implicit none

	save l

	integer :: l
	real :: vsc, asc
	
	call InPopup('on') 
	call IGrCharSize(.4,.4) 

	do
		call el_input(l) 
		if(abort) exit
		!
		call mess_laf 
		call IWinOpen(999,1,22,3) 
		call IWinOutStringXY(2,1,'ELEMENT:') 
		call IWinOutIntegerXY(10,1,l,5) 
		!
		call IWinOutStringXY(2,2,'Vx: ') 
		call IWinOutRealXY(6,2,evx(l),'(e15.8)') 
		call IWinOutStringXY(2,3,'Vy: ') 
		call IWinOutRealXY(6,3,evy(l),'(e15.8)') 
		!
		call e_vector(l,vsc,asc) 
		!
		call IWinOutCentre(5,'Press any key to continue') 
		call key_pause 
		call IGrPlotMode('N') 
		call IWinClose(1) 
	end do

end subroutine show_evec_keyboard                                                   
!----------------------------------------------------------------------
subroutine check_save_vec(same) 
	use gb 
	implicit none

	logical same 
	if(.not. same) then 
		if(yesno(' Save changes to element vector file? ',1)) then 
			call save_e_vec 
		endif 
	endif 

end subroutine check_save_vec                                                       
!-----------------------------------------------------------------
SUBROUTINE calc_vel(darcy) 
	!     Calculate average linear groundwater velocities from current nprops
	!     array and mprops file for frac3dvs.  K's and porosities come from mprops
	use gb 
	implicit none

	integer :: i, j, l, izone
	real :: dl, vxsum, vysum, head

	real akx(maxfil),aky(maxfil),por(maxfil) 
	real(dr) xil(3),yil(3),bb(3),c(3) 
	logical darcy,mprops_file 
 
	call read_mprops(akx,aky,por,mprops_file) 
	abort=.not. mprops_file 
	if(abort) then 
		return 
	endif 
 
	do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
		izone=el_area(l) 
		do  i=1,3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
			j=in(l,i) 
			xil(i)=x(j) 
			yil(i)=y(j) 
		end do 
		bb(1)=yil(2)-yil(3) 
		bb(2)=yil(3)-yil(1) 
		bb(3)=yil(1)-yil(2) 
		c(1)=xil(3)-xil(2) 
		c(2)=xil(1)-xil(3) 
		c(3)=xil(2)-xil(1) 
		dl=bb(1)*xil(1)+bb(2)*xil(2)+bb(3)*xil(3) 
		vxsum=0. 
		vysum=0. 
		do  i=1,3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
			j=in(l,i) 
			head=nprop(j) 
			vxsum=vxsum-akx(izone)*bb(i)*head !eas
			vysum=vysum-aky(izone)*c(i)*head !eas
		end do 
		vxsum=vxsum/dl 
		vysum=vysum/dl 
		if(darcy) then 
			evx(l)=vxsum 
			evy(l)=vysum 
		else 
			evx(l)=vxsum/por(izone) 
			evy(l)=vysum/por(izone) 
		endif 
	end do 
 
	call set_vec_params(evx,evy,ne,nvx_e,nvy_e,vsc_e,asc_e) 

end subroutine calc_vel                                                             
!----------------------------------------------------------------------
subroutine read_mprops(kxx,kzz,por,mprops_file) 
	use gb
	implicit none

	integer :: i, j, npstab_size, nsktab_size

	real kxx(maxfil),kzz(maxfil),por(maxfil)   ! fred allocate?
	logical mprops_file,tab_data 
	character*80 dummy 
 
	inquire(file='mprops',exist=mprops_file) 
	if(.not. mprops_file) return 
 
	open(67,file='mprops',status='unknown',  & 
	form='formatted') 
 
	i=0 
	do
		read(67,'(a)',iostat=status) dummy 
		if(status /= 0) then 
			exit
		endif
		i=i+1 
		read(67,*) kxx(i) 
		read(67,'(a)') dummy 
		read(67,*) kzz(i) 
		read(67,'(a)') dummy 
		read(67,*) por(i) 
		read(67,*) tab_data 
		if(tab_data) then 
			read(67,*) npstab_size 
			do  j=1,npstab_size                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
				read(67,'(a)') dummy 
			end do 
			read(67,*) nsktab_size 
			do  j=1,nsktab_size                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
				read(67,'(a)') dummy 
			end do 
		else 
			read(67,'(a)') dummy 
		endif 
		read(67,'(a)') dummy 
		read(67,'(a)') dummy 
		read(67,'(a)') dummy 
		read(67,'(a)') dummy 
		read(67,'(a)') dummy 
		read(67,'(a)') dummy 
		read(67,'(a)') dummy 
	end do
	
	close(67) 

end subroutine read_mprops                                                          
!----------------------------------------------------------------------
subroutine convert_evec_ascii 
    use gb 
	implicit none

	integer :: k, itrunc, len
	integer :: nfil
    character(80) :: file_list(maxfil) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.evec.'//'*',file_list,nfil) 
     
    if(nfil.le.0) return 
     
    itrunc=index(file_list(1),'.evec.') 
     
    do k=1,nfil 
        len=len_trim(file_list(k)) 
        call read_evec_file(file_list(k)(:len)) 
         
        cur_evec_name=file_list(k)(itrunc+6:) 
        ofile=cur_prefix(:flen)//'.ascii_evec.'//cur_evec_name 
        call save_evec_file_ascii(ofile) 
    end do 
     
end subroutine convert_evec_ascii                                                   
!----------------------------------------------------------------------
subroutine save_e_vec 
    use gb 
	implicit none

	integer :: i, len
     
    abort=.false. 
    
	do
		call get_pname('Vector property file name ',cur_evec_name) 
		if(abort) return 
     
		len=len_trim(cur_evec_name) 
		ofile=cur_prefix(:flen)//'.evec.'//cur_evec_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	end do
     
    CALL message(' Saving '//ofile) 
    open(9,file=ofile,status='unknown',form='unformatted') 
    write(9) cur_evec_name 
    write(9) (evx(i),evy(i),i=1,ne) 
    write(9) nvx_e,nvy_e,vsc_e,asc_e 
    close(9) 
    call IWinClose(1) 
     
    saved=.true. 
     
end subroutine save_e_vec                                                           
!----------------------------------------------------------------------
subroutine save_evec_file_ascii(filename) 
    use gb 
	implicit none

	integer :: i
    character(*) :: filename 
     
    open(9,file=filename,status='unknown',form='formatted') 
    write(9,'(a)') cur_evec_name 
    write(9,*) (evx(i),evy(i),i=1,ne) 
    write(9,*) nvx_e,nvy_e,vsc_e,asc_e 
     
    close(9) 
     
end subroutine save_evec_file_ascii                                                 
!----------------------------------------------------------------------
subroutine read_evec 
    use gb 
	implicit none

	integer :: i, itrunc 
	integer :: nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.evec.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No element vector files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'Evec prefix_list array') 
    itrunc=index(file_list(1),'.evec.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+6:) 
    end do 
     

    ifil_old=ifil 
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Element vector files ','vector.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_evec_name=file_list(ifil)(itrunc+6:) 
		call read_evec_file(file_list(ifil)) 
    end select
     
    deallocate(prefix_list) 
     
end subroutine read_evec                                                            
!----------------------------------------------------------------------
subroutine read_evec_file(ifile) 
    use gb 
	implicit none

    integer :: i
	character(*) :: ifile 
    character*50 dummy 
     
     
    open(9,file=ifile,status='unknown',form='unformatted') 
    read(9) dummy 
    read(9,iostat=status) (evx(i),evy(i),i=1,ne) 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read vector data, file:',ifile) 
		close(9) 
		return
	endif

    read(9,iostat=status) nvx_e,nvy_e,vsc_e,asc_e 
	if(status /= 0) then 
		call range_error('FILE READ:','Generating default vector information, file:',ifile) 
		call set_vec_params(evx,evy,ne,nvx_e,nvy_e,vsc_e,asc_e) 
		if(vmax.le.0) then 
			call range_error('Maximum vector magnitude',  & 
			'is equal to 0.',  & 
			'No vectors will be plotted.') 
			abort=.true. 
		endif 
		close(9) 
		return
	endif
     
	close(9) 

end subroutine read_evec_file                                                       
!----------------------------------------------------------------------
subroutine read_evec_file_ascii(ifile) 
    use gb 
	implicit none

    integer :: i
    character(*) :: ifile 
     
    open(9,file=ifile,status='unknown',form='formatted') 
    read(9,'(a)') cur_evec_name 
    read(9,*,iostat=status) (evx(i),evy(i),i=1,ne) 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read vector data, file:',ifile) 
		close(9) 
		return
	endif

    read(9,*,iostat=status) nvx_e,nvy_e,vsc_e,asc_e 
	if(status /= 0) then 
		call range_error('FILE READ:','Generating default vector information, file:',ifile) 
		call set_vec_params(evx,evy,ne,nvx_e,nvy_e,vsc_e,asc_e) 
		if(vmax.le.0) then 
			call range_error('Maximum vector magnitude',  & 
			'is equal to 0.',  & 
			'No vectors will be plotted.') 
			abort=.true. 
		endif 
		close(9) 
		return
	endif
     
	close(9) 

end subroutine read_evec_file_ascii                                                 
!----------------------------------------------------------------------
subroutine c_vec_form(nvx,nvy,vsc,asc) 
    use gb 
	implicit none

	integer :: kexit

    integer :: nvx, nvy, ncol_old
	real :: vsc, asc
	external c_vec_form_chk 
    character*20 fmt_str 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,24) 
    call IFormLoad('w',formdir(:frmlen)//'vector.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormProtection(8,'U') 
    call IFormPutString(8,fmt_str(vmin,nfrmt_evec)) 
    call IFormProtection(8,'P') 
    call IFormProtection(10,'U') 
    call IFormPutString(10,fmt_str(vmax,nfrmt_evec)) 
    call IFormProtection(10,'P') 
    call IFormPutString(501,cur_evec_name) 
    call iplt_set(iplt,do_evname) 
    call iplt_set(iplt,do_evectors) 
    call IFormPutMenu(505,yn,2,iplt) 
    call IFormPutReal(506,vsc,frmt(nfrmt_gen)) 
    call IFormPutReal(507,asc,frmt(nfrmt_gen)) 
    call IFormPutInteger(508,nvx) 
    call IFormPutInteger(509,nvy) 
    call iplt_set(iplt,log_vectors) 
    call IFormPutMenu(510,linlog,2,iplt) 
    call iplt_set(iplt,sc_arrows) 
    call IFormPutMenu(513,arrw_scl,2,iplt) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,c_vec_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('vector.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return

		case (27)
			call IWinClose(1) 
			ncol_old=ncol_vec 
			ncol_vec=black 
			if(do_evectors) then 
				call IMouseCursorHide 
				call plot_vec_name(vsc_e,asc_e) 
			endif 
			call IFormGetString(501,cur_evec_name) 
			call IFormGetMenu(505,iplt) 
			call flag_set(iplt,do_evectors) 
			call IFormGetReal(506,vsc) 
			call IFormGetReal(507,asc) 
			call IFormGetInteger(508,nvx) 
			call IFormGetInteger(509,nvy) 
			call IFormGetMenu(510,iplt) 
			call flag_set(iplt,log_vectors) 
			call IFormGetMenu(513,iplt) 
			call flag_set(iplt,sc_arrows) 

        case default
			call IWinClose(1) 
			call IFormGetString(501,cur_evec_name) 
			call IFormGetMenu(505,iplt) 
			call flag_set(iplt,do_evectors) 
			call IFormGetReal(506,vsc) 
			call IFormGetReal(507,asc) 
			call IFormGetInteger(508,nvx) 
			call IFormGetInteger(509,nvy) 
			call IFormGetMenu(510,iplt) 
			call flag_set(iplt,log_vectors) 
			call IFormGetMenu(513,iplt) 
			call flag_set(iplt,sc_arrows) 
			call do_screen_plot 
            exit
        end select
    end do

end subroutine c_vec_form                                                           
!----------------------------------------------------------------------
subroutine c_vec_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield, iexitk
	real :: vsc_f, asc_f
	integer :: nvx_f, nvy_f

    select case (ifield)
    case (506) 
        call IFormGetReal(506,vsc_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=506 
            call IFormPutReal(506,1.0,frmt(nfrmt_gen)) 
        else if(vsc_f.le.0.0) then 
            call warn_wait  & 
            ('Vector length size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=506 
            call IFormPutReal(506,.1,frmt(nfrmt_gen)) 
        endif 
    case (507)  
        call IFormGetReal(507,asc_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,1.0,frmt(nfrmt_gen)) 
        else if(asc_f.le.0.0) then 
            call warn_wait  & 
            ('Arrow head size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,.1,frmt(nfrmt_gen)) 
        endif 
    case (508) 
        call IFormGetInteger(508,nvx_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=508 
            call IFormPutInteger(508,30) 
        else if(nvx_f.le.0) then 
            call warn_wait  & 
            ('Number of vectors in X <= 0 ... will reset') 
            iexitk=0 
            ifield=508 
            call IFormPutInteger(508,1) 
        endif 
    case (509)  
        call IFormGetInteger(509,nvy_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=509 
            call IFormPutInteger(509,30) 
        else if(nvy_f.le.0) then 
            call warn_wait  & 
            ('Number of vectors in Y <= 0 ... will reset') 
            iexitk=0 
            ifield=509 
            call IFormPutInteger(509,1) 
        endif 
    end select 

end subroutine c_vec_form_chk                                                       
!----------------------------------------------------------------------
recursive subroutine c_rvec_form
	use gb 
	implicit none

	integer :: ncol_old
	integer :: kexit

	integer, parameter :: mv_vec=27
	external c_rvec_form_chk 
	character*20 fmt_str 

	abort=.false. 
	call form_laf 

	!     Define a new form by reading it from a file
	outer: do
		call IWinOpen(nwx,nwy,54,19) 
		call IFormLoad('w',formdir(:frmlen)//'rvec.ifd',-1) 

		!     Display the form and set the initial default values and
		!     field to first one
		call IFormProtection(8,'U') 
		call IFormPutString(8,fmt_str(vmin,nfrmt_evec)) 
		call IFormProtection(8,'P') 
		call IFormProtection(10,'U') 
		call IFormPutString(10,fmt_str(vmax,nfrmt_evec)) 
		call IFormProtection(10,'P') 
		call IFormPutString(501,cur_evec_name) 
		call iplt_set(iplt,do_evname) 
		call IFormPutMenu(502,yn,2,iplt) 
		call IFormPutReal(512,vref,frmt(nfrmt_evec)) 
		call IFormPutReal(503,vecl_sz,frmt(nfrmt_gen)) 
		call IFormPutMenu(504,frmt,11,nfrmt_evec) 
		call IFormPopUpMenu(504,11) 
		call IFormShow 
		ifinit = 501 

        !     Allow the user to edit the form
        do
            call IFormEditUser(ifinit,ifexit,c_rvec_form_chk)

            kexit=InfoInput(55)

            select case (kexit)
            case (help)
                call do_help('vector.edt')
                ifinit = ifexit
            case (escape)
                ifexit = 0
                abort=.true.
                call IWinClose(1)
                return

            case (mv_vec)
				call IWinClose(1) 
				ncol_old=ncol_vec 
				ncol_vec=black 
				if(do_evectors) then 
					call IMouseCursorHide 
					call plot_vec_name(vsc_e,asc_e) 
				endif 
				call IFormGetString(501,cur_evec_name) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_evname) 
				call IFormGetReal(512,vref) 
				call IFormGetReal(503,vecl_sz) 
				call IFormGetMenu(504,nfrmt_evec) 
				ncol_vec=ncol_old 
				if(do_evectors) then 
					call IMouseCursorHide 
					call plot_vec_name(vsc_e,asc_e) 
				endif 
				call move_vec_name 
     
				call IWinClose(1) 
				cycle outer

            case default
				call IWinClose(1) 
				call IFormGetString(501,cur_evec_name) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_evname) 
				call IFormGetReal(512,vref) 
				call IFormGetReal(503,vecl_sz) 
				call IFormGetMenu(504,nfrmt_evec) 
				call do_screen_plot 
                exit outer
            end select
        end do
    end do outer


end subroutine c_rvec_form                                                      
!----------------------------------------------------------------------
subroutine c_rvec_form_chk(ifield,iexitk) 
	use gb 
	implicit none

	integer :: ifield, iexitk, nfrmt_evec_f
	real :: vecl_sz_f, vref_f
	character*20 fmt_str 

    select case (ifield)
	case (503) 
		call IFormGetReal(503,vecl_sz_f) 
		if(InfoError(1).eq.32) then 
			iexitk=0 
			ifield=503 
			call IFormPutReal(503,1.0,frmt(nfrmt_gen)) 
		else if(vecl_sz_f.le.0.0) then 
			call warn_wait  & 
			('Vector name size <= 0.0 ... will reset') 
			iexitk=0 
			ifield=503 
			call IFormPutReal(503,.1,frmt(nfrmt_gen)) 
		endif 
	case (512)
		call IFormGetReal(512,vref_f) 
		if(InfoError(1).eq.32) then 
			iexitk=0 
			ifield=512 
			call IFormPutReal(512,1.0,frmt(nfrmt_evec)) 
		else if(vref_f.le.0.0) then 
			call warn_wait  & 
			('Reference vector <= 0.0 ... will reset') 
			iexitk=0 
			ifield=512 
			call IFormPutReal(512,1.,frmt(nfrmt_evec)) 
		endif 
	case (504) 
		call IFormGetMenu(504,nfrmt_evec_f) 
		call IFormProtection(8,'U') 
		call IFormPutString(8,fmt_str(vmin,nfrmt_evec_f)) 
		call IFormShowField(8) 
		call IFormProtection(8,'P') 
		call IFormProtection(10,'U') 
		call IFormPutString(10,fmt_str(vmax,nfrmt_evec_f)) 
		call IFormShowField(10) 
		call IFormProtection(10,'P') 
	end select

end subroutine c_rvec_form_chk                                                      
!----------------------------------------------------------------------
subroutine plot_vec_name(vsc,asc) 
	use gb 
	implicit none

	integer :: lcur, istrt, iend
	real :: phi_s, v_u, vsc, asc, vl, a_fac, a_w, a_l, delx, dely, xe, ye
	real :: xlinc, xcur, phi_prime, phi_comp, dax, day 
	character*20 vref_str 
	character*20 fmt_str,label 

	call IGrCharJustify('C') 
	call IGrCharSize(cx*vecl_sz,cy*vecl_sz) 

	call IGrColourN(ncol_vec) 
	call IGrFillPattern(4,0,0) 
	call IGrMoveTo(xvec,yvec) 

	phi_s=0.0 
	if(log_vectors) then 
		v_u=vref*vsc/sy*(gxmax-gxmin)/vmax*0.05 
		vl=sqrt(sx**2*sy**2/((sy*sin(phi_s))**2 +  & 
		(sx*cos(phi_s))**2)) * v_u 
	else 
		v_u=vref*vsc/sy*(gxmax-gxmin)/vmax*0.05 
		vl=sqrt(sx**2*sy**2/((sy*sin(phi_s))**2 +  & 
		(sx*cos(phi_s))**2)) * v_u 
	endif 

	if(sc_arrows) then 
		a_fac=(vref)/(vmax) 
	else 
		a_fac=1.0 
	endif 
	a_w=a_fac*asc/sy*(gxmax-gxmin)*0.002 
	a_l=a_w*3. 

	delx=vl*cos(phi_s) 
	dely=vl*sin(phi_s) 
	xe=xvec+delx 
	ye=yvec+dely 
	call IMouseCursorHide 
	call IGrLineTo(xe,ye) 
	if(log_vectors) then 
		xlinc=(xe-xvec)/(vlmax-vlsml+1.0) 
		xcur=xvec+xlinc 
		lcur=int(vlsml) 
		do 
			call IGrMoveTo(xcur,yvec) 
			call IMouseCursorHide 
			call IGrLineTo(xcur,yvec-xtic) 
			call IntegerToString(lcur,label,'(I10)') 
			call ILocateString(label,istrt,iend) 
			call IMouseCursorHide 
			call IGrCharOut(xcur,yvec-xtic*2.5,label(istrt:iend)) 
			xcur=xcur+xlinc 
			lcur=lcur+1 
			if((xe-xcur) .le. 1.0e-3) exit
		end do	 
	endif 
	phi_prime=0.0 
	phi_comp=pi/2. 
	dax=a_w*cos(phi_comp)*xy_ratio 
	day=-(a_w*sin(phi_comp)) 
	call IGrTriangle(  & 
	xe+dax,                    ye+day,  & 
	xe+a_l*cos(phi_prime)*xy_ratio,  & 
	ye+a_l*sin(phi_prime),  & 
	xe-dax,                    ye-day) 

	call IGrCharJustify('L') 
	if(log_vectors) then 
		vref_str=fmt_str(vlmax,nfrmt_evec) 
	else 
		vref_str=fmt_str(vref,nfrmt_evec) 
	endif 
	call IGrColourN(ncol_vecn) 
	call ILocateString(vref_str,istrt,iend) 
	call IGrMoveToRel(0.,cy*vecl_sz/2.) 
	call IGrCharOutRel('   '//vref_str(istrt:iend)) 
	call IGrCharOutRel('     '//cur_evec_name) 

end subroutine plot_vec_name                                                        
!----------------------------------------------------------------------
subroutine e_vector(l,vsc,asc) 
	use gb 
	implicit none

	integer :: l
	real :: h_pi, phi_s, xdir, ydir, vmag, vfac, v_u, vsc, asc, vl, a_fac, a_w, a_l
	real :: delx, dely, xe, ye, phi_prime, phi_comp, dax, day
	real(dr) xc,yc

	h_pi=pi/2. 

	call IGrColourN(ncol_vec) 
	call IGrFillPattern(4,0,0) 

	call find_centroid(l,xc,yc) 
	if(abs(evx(l)).gt.1.e-37) then 
		phi_s=abs(atan(evy(l)/(evx(l)))) 
	else 
		phi_s=h_pi 
	endif 
	xdir=1. 
	if(evx(l).lt.0.0) then 
		xdir=-1. 
	endif 
	ydir=1. 
	if(evy(l).lt.0.0) then 
		ydir=-1. 
	endif 

	vmag=sqrt(evx(l)**2+evy(l)**2) 
	if(log_vectors) then 
		if(vmag.gt.0.0) then 
			vfac=(log10(vmag)-vlsml+1.0)/(vlmax-vlsml+1.0) 
		else 
			vfac=0.0 
		endif 
		v_u=vfac*vref*vsc/sy*(gxmax-gxmin)/vmax*0.05 
		vl=sqrt(sx**2*sy**2/((sy*sin(phi_s))**2 +  & 
		(sx*cos(phi_s))**2)) * v_u 
	else 
		v_u=vmag*vsc/sy*(gxmax-gxmin)/vmax*0.05 
		vl=sqrt(sx**2*sy**2/((sy*sin(phi_s))**2 +  & 
		(sx*cos(phi_s))**2)) * v_u 
	endif 

	!     Plot the vector if vl > 0.0
	if(vl.gt.0) then 
		if(sc_arrows) then 
			a_fac=(vmag)/(vmax) 
		else 
			a_fac=1.0 
		endif 
		a_w=a_fac*asc/sy*(gxmax-gxmin)*0.002 
		a_l=a_w*3. 
		delx=xdir*vl*cos(phi_s) 
		dely=ydir*vl*sin(phi_s) 
		call IGrMoveTo(sngl(xc),sngl(yc)) 
		xe=xc+delx 
		ye=yc+dely 
		call IMouseCursorHide 
		call IGrLineTo(xe,ye) 

		!       Plot the arrow head
		if(abs(evx(l)).gt.1.e-37) then 
			phi_prime=abs(atan((evy(l)*xy_ratio)/evx(l))) 
		else 
			phi_prime=h_pi 
		endif 
		if(evx(l)*evy(l).ge.0.0) then 
			phi_comp=h_pi-phi_prime 
		else 
			phi_comp=h_pi+phi_prime 
		endif 
		dax=a_w*cos(phi_comp)*xy_ratio 
		day=-(a_w*sin(phi_comp)) 
		call IGrTriangle(  & 
		xe+dax,                    ye+day,  & 
		xe+xdir*a_l*cos(phi_prime)*xy_ratio,  & 
		ye+ydir*a_l*sin(phi_prime),  & 
		xe-dax,                    ye-day) 
	endif 

end subroutine e_vector                                                             
