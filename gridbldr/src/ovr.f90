!----------------------------------------------------------------------
subroutine contours_to_overlay(prop,cmin,cmax,cint) !,ncol_tot)
    use gb 
	implicit none

    integer :: i,j, i1, i2, i3, len, pnt 
	real :: px(2), py(2), prop(ne), cmin, cmax, cint, cntr, cur_y, dy, rmu, emin, emax

    !     contour function over elements
     
    len=iactuallength(cur_nprp_name) 
    ofile=cur_nprp_name(:len)//'.ovr' 
    open(98,file=ofile,status='unknown',form='formatted') 
    write(98,*) cur_nprp_name(:len)//' contours from GB' 
    write(98,*) '.true.' 
    write(98,*) '-999.   -999.' 
     
     
    if(do_ncolours) then ! white contours
        call IGrColourN(ncol_cntr) 
    else 
        call col_num(cmin,cmax,ncol_tot) 
    endif 
     
    cntr=cmin 
    cur_y=ycbar_min 
    dy=(ycbar_max-ycbar_min)/(ncol_tot) 
    j=1 
	do
		if(.not. do_ncolours) then 
			!call IGrColourN(cm(j))
			!call IGrmoveto(xcbar_min,cur_y)
			!call IGRlineto(xcbar_max,cur_y)
			!call plabel(cntr,cbartl_x,cur_y,nfrmt_cbar,cbarl_sz,ncol_cbar)
			cur_y=cur_y+dy 
		endif 
		call IGrColourN(cm(j)) 
     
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
					!call IMouseCursorHide
					!call IGrMoveTo(Px(1),Py(1))
					!call IGrLineTo(Px(2),Py(2))
					write(98,*) px(1), py(1) 
					write(98,*) px(2), py(2) 
					write(98,*) '-999. -999.' 
				Endif 
			Endif 
		end do 
     
		cntr=cntr+cint 
		j=j+1 
		if (cntr > cmax) exit 
	end do
     
    close(98) 

end subroutine contours_to_overlay                                                  
!----------------------------------------------------------------------
subroutine read_overlay 
    use gb 
	implicit none

	integer :: iovr
	real(dr) :: xc, yc

    novr=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,'*.OVR',ovr_file,novr) !fred .ovr assumed overlay data extension

	if(novr.le.0) then
		call range_error('File error','No overlay files exist',' ')
		abort=.true.
		return
	endif

	call scrl_menu(ovr_file,novr,nwx,nwy,'Overlay files ','overlay.rd',iovr) 

	select case (iovr)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
        !       deallocate existing overlay arrays
        deallocate(xo,yo,zo) 
        ! fred user modified local limits file limits.gb
        ! If file not there then gb writes a default one and reads it from then on
        ! user can then modify it as necessary
        allocate(xo(250000),yo(250000),zo(250000),stat=ialloc) 
        call check_alloc(ialloc,'Overlay arrays') 
         
         
        cur_ovr_file=ovr_file(iovr) 
        open(98,file=cur_ovr_file,form='formatted') 
        read(98,'(a)') cur_ovr_name 
        read(98,*) plan_view_file 
        read(98,*) xo(1),yo(1) 
         
		nnovr=1 
		do 
			read(98,*,iostat=status)  xc,yc  
			if(status /= 0) exit 
         
			nnovr=nnovr+1 
			xo(nnovr)=xc 
			yo(nnovr)=yc 
		end do 

		close(98) 

	end select
     
end subroutine read_overlay                                                         
!----------------------------------------------------------------------
subroutine overlay_menu 
    use gb 
	implicit none

	integer :: i

	integer :: iopt
	character(21) :: option_list(7)
	option_list=(/	'Flag', &
					'Colour', &
					'Enable', &
					'Overlay from contours',  & 
					'Show all',  & 
					'Info', &
					'Tag ovr file' &
				/) 
     
    if(do_ovr) option_list(3)='Disable' 

	novr=maxfil 
	call IOsDirName(curdir) 
	call iosdirentrytype('fd') 
	call iosdirlist(curdir,'*.OVR',ovr_file,novr) !fred .ovr assumed overlay data extension

    if(novr.gt.0) then 
        do i=1,novr 
            open(9,file=ovr_file(i),form='formatted') 
            read(9,'(a)',iostat=status) cur_ovr_name 
			if(status /= 0) then 
				call range_error('File error reading overlay file:',ovr_file(i),' ')
				abort=.true.
				return
			endif
            close(9) 
        end do 
	else
		call range_error('File error','No overlay files exist',' ')
		abort=.true.
		return
    endif 

    iopt=1 
	do
		call vmenu(option_list,7,nwx,nwy,'Overlays','ovr.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call flag_ovr 
		case (2) 
			call ovr_colours 
		case (3) 
			do_ovr=.not. do_ovr 
			if(do_ovr) then 
				option_list(3)='Disable' 
			else 
				option_list(3)='Enable' 
			endif 
			call do_screen_plot 
		case (4) 
			call contours_to_overlay(nprop,cmin_n,cmax_n,cint_n) 
		case (5) 
			do i=1,novr 
				do_iovr(i)=.true. 
				ncol_iovr(i)=3 
			enddo 
		case (6) 
			call show_ovr_mouse	 
		case (7) 
			call tag_ovr_file	 
		endselect
	end do
     
    call write_ovr_defaults 
     
end subroutine overlay_menu                                                         
!----------------------------------------------------------------------
subroutine show_ovr_mouse 
    use gb 
	implicit none

    integer :: iovr
	logical :: right 
    real(dr) :: xm,ym 
     
    call InPopup('ON') 
    call IGrCharSize(.4,.4) 
    do
		call mouse_show_read(xm,ym,right,'nshow.mse') 
		if (right) exit

		call find_ovr(xm,ym,iovr) 
		if(iovr==-1) return

		call draw_ovr(iovr,yellow,sn_sz) 
		call mess_laf 
		call IWinOpen(999,1,34,8) 
		call IWinOutStringXY(2,1,'OVERLAY:') 
		call IWinOutIntegerXY(8,1,iovr,8) 
		call IWinOutStringXY(2,4,ovr_file(iovr)) 
		call IWinOutCentre(8,'Press any key to continue') 
		call key_pause 
		call IGrPlotMode('N') 
		call IWinClose(1) 
    end do 

end subroutine show_ovr_mouse                                                       
!----------------------------------------------------------------------
subroutine tag_ovr_file 
    use gb 
	implicit none

    integer :: iovr
	logical :: right 
    real(dr) :: xm,ym 
     
    call InPopup('ON') 
    call IGrCharSize(.4,.4) 
    do
		call mouse_show_read(xm,ym,right,'nshow.mse') 
		if (right) exit

		call find_ovr(xm,ym,iovr) 
		if(iovr==-1) return

		call tag_ovr(iovr) 
		call mess_laf 
		call IWinOpen(999,1,34,8) 
		call IWinOutStringXY(2,1,'TAGGING OVERLAY:') 
		call IWinOutIntegerXY(8,2,iovr,8) 
		call IWinOutStringXY(2,4,ovr_file(iovr)) 
		call IWinOutCentre(8,'Press any key to continue') 
		call key_pause 
		call IGrPlotMode('N') 
		call IWinClose(1) 
    end do 

end subroutine tag_ovr_file                                                       
!----------------------------------------------------------------------
subroutine find_ovr(x1,y1,p_ovr) 
    use gb 
	implicit none

    integer :: i, p_ovr 
    real(dr) :: x1,y1, xe, ye, xc, yc, xa, ya, xm, ym
	real :: dist_min, dummy, f1
    logical :: seg_start 

    p_ovr=-1 
    dist_min=1.0e20 
    do i=1,novr 
        if(do_iovr(i)) then 
            open(8,file=ovr_file(i),status='unknown',form='formatted') 
            read(8,10) dummy 
            10        format(a) 
            read(8,*) plan_view_file 
            read(8,*) xe,ye 
            seg_start=.false. 

			do
				read(8,*,iostat=status) xc,yc 
				if(status /= 0) exit 

				if(abs(xc-xe).lt.1.e-5) then 
					seg_start=.false. 
				else 
					if(.not. seg_start) then 
						xa=xc 
						ya=yc 
						seg_start=.true. 
					else 
						xm=(xc+xa)/2.0 
						ym=(yc+ya)/2.0 
						if(plan_view_file)then 
							f1=sqrt((x1-xm)**2+((y1-ym))**2) 
						else 
							f1=sqrt((x1-xm)**2+((y1-ym)*xy_ratio)**2) 
						endif 
						if(f1.lt.dist_min) then 
							p_ovr=i 
							dist_min=f1 
						endif 
						xa=xc 
						ya=yc 
					endif 
				endif 

            end do

            close(8) 

        endif 
    enddo 

end subroutine find_ovr                                                             
!----------------------------------------------------------------------
subroutine draw_ovr(i,ncol,sz) 
    use gb 
	implicit none

	integer :: i, ncol, ilbl
	real :: sunit, sz
	real(dr) :: xe, ye, xc, yc
    character(50) :: dummy 
    logical :: seg_start 

    sunit=(gxmax-gxmin)/100.0 
    !call IGrFillPattern(4,0,0)
    open(8,file=ovr_file(i),status='unknown',form='formatted') 
    read(8,10) dummy 
    10        format(a) 
    read(8,*) plan_view_file 
    read(8,*) xe,ye 
    seg_start=.false. 

	ilbl=0
	do
		read(8,*,iostat=status) xc,yc 
		if(status /= 0) exit 

		if(abs(xc-xe).le.1.e-5) then
			ilbl=ilbl+1
			cycle
		endif 

		if(.not. seg_start) then 
			call IGrColourN(blue) 
			seg_start=.true. 
		else 
			call IGrColourN(ncol) 
		end if 
     
		call IMouseCursorHide 
		call IGrCircle(sngl(xc),sngl(yc),sunit*sz) 
        call plabel3(ilbl,xc,yc,bnl_sz,white) 
		call IMouseCursorShow 

    end do

    close(8) 

end subroutine draw_ovr                                                             
!----------------------------------------------------------------------
subroutine tag_ovr(i) 
    use gb 
	implicit none

	integer :: i,  ilbl
	real :: sunit
	real(dr) :: xe, ye, xc, yc
    character(50) :: dummy 
    character(90) :: fname 
    logical :: seg_start 

    sunit=(gxmax-gxmin)/100.0 
    !call IGrFillPattern(4,0,0)
	fname='tagged_'//ovr_file(i)
	open(9,file=fname,status='unknown',form='formatted')
    open(8,file=ovr_file(i),status='unknown',form='formatted') 
    read(8,10) dummy 
    10        format(a) 
	write(9,10) dummy

    read(8,*) plan_view_file 
	write(9,*) plan_view_file
    read(8,*) xe,ye 
    write(9,*) xe,ye 
    seg_start=.false. 

	ilbl=0
	do
		read(8,*,iostat=status) xc,yc 
		if(status /= 0) exit 

		write(9,*) xc,yc,ilbl 

		if(abs(xc-xe).le.1.e-5) then
			ilbl=ilbl+1
			cycle
		endif 
    end do

    close(8)
	close(9) 

end subroutine tag_ovr                                                             
!----------------------------------------------------------------------
subroutine read_ovr_defaults 
    use gb 
	implicit none

	integer :: i, j

    ofile=cur_prefix(:flen)//'.odf' 
    inquire(file=ofile,exist=file_exists) 
    if(file_exists) then 
        open(9,file=ofile,status='unknown',form='formatted') 
        read(9,*) do_ovr 

        i=1 
		do
			read(9,*,iostat=status) do_iovr(i),ncol_iovr(i)
			if(status /= 0) exit 

			i=i+1 
        end do
         
        i=i-1 
        if(i.lt.novr) then 
            do j=i+1,novr 
                do_iovr(j)=.false. 
                ncol_iovr(j)=223 
            enddo 
        endif 
        close(9) 
    else 
        do i=1,novr 
            do_iovr(i)=.false. 
            ncol_iovr(i)=223 
        enddo 
    endif 

end subroutine read_ovr_defaults                                                    
!----------------------------------------------------------------------
subroutine write_ovr_defaults 
    use gb 
	implicit none

	integer :: i

    ofile=cur_prefix(:flen)//'.odf' 
    open(9,file=ofile,status='unknown',form='formatted') 
    write(9,*) do_ovr 
    do i=1,novr 
        write(9,*) do_iovr(i),ncol_iovr(i) 
    enddo 
    close(9) 

end subroutine write_ovr_defaults                                                   
!----------------------------------------------------------------------
subroutine flag_ovr 
    use gb 
	implicit none

	integer :: i, iopt, kexit

    character(52) :: flags(maxfil) 
     
    do i=1,novr 
        flags(i)='  '//ovr_file(i) 
    enddo 

    !     Set overlays as flagged if .true.
    do i=1,novr 
        call flag_menu_item(do_iovr(i),flags(i)) 
    enddo 

    call InMultiple('*') 
    do 
		call menu_laf 
		iopt=IMenuScroll(flags,novr,nwx,nwy,'OVERLAY PLOT FLAGS',20,2,1) 
		
		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help) 
			call do_help('flag_ovr.mnu') 
			cycle 

		case default
			exit

		end select 
	end do

    !     Reset all flags
    do i=1,novr 
        do_iovr(i)=.false. 
        if(flags(i)(1:1).eq.'*') do_iovr(i)=.true. 
    enddo 
    call InMultiple(' ') 
    call do_screen_plot 

end subroutine flag_ovr                                                             
!----------------------------------------------------------------------
subroutine plot_overlays 
    use gb 
	implicit none

	integer :: i
	real(dr) :: xe, ye
	real :: xc, yc
    character(50) :: dummy 
    logical :: seg_start 

    do i=1,novr 
        if(do_iovr(i)) then 
            call IGrColourN(ncol_iovr(i)) 
            open(8,file=ovr_file(i),status='unknown',form='formatted') 
            read(8,10) dummy 
            10        format(a) 
            read(8,*) plan_view_file 
            read(8,*) xe,ye 
            seg_start=.false. 

			do 
				read(8,*,iostat=status) xc,yc  
				if(status /= 0) exit 

				if(abs(xc-xe).lt.1.e-5) then 
					seg_start=.false. 
				else 
					if(.not. seg_start) then 
						call IGrMoveTo(xc,yc) 
						seg_start=.true. 
					else 
						call IGrLineTo(xc,yc) 
					endif 
				endif 
			end do
            close(8) 
        endif 
    enddo 

end subroutine plot_overlays                                                        
!----------------------------------------------------------------------
subroutine ovr_colours 
    use gb 
	implicit none

	integer :: iopt

	iopt=1
	do
		call scrl_menu(ovr_file,novr,nwx,nwy,'Overlay colour','ovr_col.mnu',iopt) 

		select case (iopt)
	    case (scr_menu_escape)  ! user escaped from menu
			exit 
		case default
			call IGrAreaClear 
			call IGrUnits(-3.,-3.,18.,19.) 
			call draw_palette2 
			call pick_colour(ovr_file(iopt),ncol_iovr(iopt)) 
			call IGrAreaClear 
		end select
	end do

	call IWinClose(1) 
	if(have_grid) then 
		call screen_scale 
		call do_screen_plot 
	endif 

end subroutine ovr_colours                                                          

