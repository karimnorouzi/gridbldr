 
!----------------------------------------------------------------------
subroutine do_screen_plot 
    use gb 
	implicit none 

	integer :: i
    
	call IMouseCursorHide 
    call IGrAreaClear 
    if(bg_flipped) then 
        call igrcolourn(white) 
        call igrfillpattern(4,0,0) 
        call igrrectangle(gxmin-(gxmax-gxmin)*sxmin/InfoScreen(4),  & 
        gymin-(gymax-gymin)*symin/InfoScreen(5),  & 
        gxmax+(gxmax-gxmin)*(InfoScreen(4)-sxmax)/InfoScreen(4),  & 
        gymax+(gymax-gymin)*(InfoScreen(5)-symax)/InfoScreen(5)) 
        call igrfillpattern(0,0,0) 
    endif 
    if(do_xaxis) call plot_xax 
    if(do_yaxis) call plot_yax 
    if(do_evectors) then 
        if(do_evname) call plot_vec_name(vsc_e,asc_e) 
    endif 
    do  i=1,3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         
        if(do_title(i)) call plot_title(i) 
    end do 
    if(zoomed) call IGrViewport(.1,.1,.9,.9) 
    if(do_gendat) then 
        call plot_gendat 
        if(do_ndnm) call plot_ndnm 
        call plot_fld_data 
        call plot_fld_legend 
        call plot_current_overlay 
    else if(do_svgm) then 
        call plot_semivariogram 
    else if(do_chosen) then 
        if(do_nodes) then 
            call colour_option 
            call contour_option 
            if(do_grid) then 
                if(do_elsh) then 
                    call plot_elsh 
                else 
                    call plot_grid 
                endif 
            endif 
            call show_n_chosen 
            if(do_obnd) call plot_outer_boundary 
            if(do_abnd) call plot_area_boundaries 
            call plot_fld_data 
             
        else if(do_segs) then 
            call show_s_chosen 
            if(do_obnd) call plot_outer_boundary 
            if(do_abnd) call plot_area_boundaries 
        else 
            call colour_option 
            call contour_option 
            call show_e_chosen 
            if(do_grid) then 
                if(do_elsh) then 
                    call plot_elsh 
                else 
                    call plot_grid 
                endif 
            endif 
            if(do_obnd) call plot_outer_boundary 
            if(do_abnd) call plot_area_boundaries 
        endif 
        if(do_comp) call plot_company_name 
        if(do_date) call plot_date 
        if(do_elnm) call plot_elnm 
        if(do_ndnm) call plot_ndnm 
        if(do_segnm) call plot_segnm 
    else if(do_bplot) then 
        if(do_elnm) call plot_elnm 
        if(do_ndnm) call plot_ndnm 
        if(do_segnm) call plot_segnm 
        if(do_abnd) call plot_area_boundaries 
        if(do_obnd) call plot_outer_boundary 
        call plot_bnode_type 
    else if(do_flonet) then 
        if(do_abnd) call plot_area_boundaries 
        if(do_obnd) call plot_outer_boundary 
        if(do_comp) call plot_company_name 
        if(do_date) call plot_date 
        call plot_fld_data 
        call plot_fld_legend 
        call contour_n_values(first,hmin,hmax,hint) !,ncol_tot)
        call plot_first_name 
        call IGrLineType(1) 
        call contour_n_values(stream,smin,smax,sint) !,ncol_tot)
        call IGrLineType(0) 
        call plot_second_name 
        if(do_evectors) then 
            call e_vectors(nvx_e,nvy_e,vsc_e,asc_e) 
        endif 
    else 
        call colour_option 
        if(do_grid) then 
            if(do_elsh) then 
                call plot_elsh 
            else 
                call plot_grid 
            endif 
        endif 
        if(do_node) call plot_nodes 
        if(do_elnm) call plot_elnm 
        if(do_ndnm) call plot_ndnm 
        if(do_segnm) call plot_segnm 
        if(do_abnd) call plot_area_boundaries 
        if(do_obnd) call plot_outer_boundary 
        if(do_comp) call plot_company_name 
        if(do_date) call plot_date 
        call contour_option 
        call plot_fld_data 
        call plot_fld_legend 
        if(do_evectors) then 
            call e_vectors(nvx_e,nvy_e,vsc_e,asc_e) 
        endif 
    endif 
    if(do_rch) then 
        call plot_reach 
        call plot_hec2_to_reach 
    endif 
    if(do_hyd) then 
        call plot_hyd 
    endif 
     
    if(do_ovr .and. .not. do_gendat) call plot_overlays 
    if(zoomed) call IGrViewport(.0,.0,1.,1.) 
    if(.not. do_chosen .and. .not. do_svgm) call colour_bar_option 
    call IMouseCursorShow 

end subroutine do_screen_plot                                                       
!----------------------------------------------------------------------
subroutine c_padj_form 
    use gb 
	implicit none 

	integer :: ihcopt, kexit


    external c_padj_form_chk 
     
    abort=.false. 
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,15) 
    call IFormLoad('w',formdir(:frmlen)//'padjust.ifd',-1) 
     
    !     Display the form and set the initial default values and
    !     field to first one
    if(i_hcdrv.eq.1) then 
        ihcopt=3 
    else if(i_hcdrv.eq.2) then 
        if(hce.eq.'ps') then 
            ihcopt=1 
        else 
            ihcopt=2 
        endif 
    else if(i_hcdrv.eq.6) then 
        ihcopt=4 
    endif 
    call IFormPutMenu(501,drivers,5,ihcopt) 
    call IFormPopUpMenu(501,5) 
    call IFormPutReal(502,padj_s,frmt(nfrmt_gen)) 
    call IFormPutReal(503,padj_h,frmt(nfrmt_gen)) 
    call IFormPutReal(504,padj_v,frmt(nfrmt_gen)) 
    call IFormPutMenu(505,orient,2,i_orient) 
    call IFormPopUpMenu(505,2) 
    call IFormShow 
    ifinit = 501 
     
    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,c_padj_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('hardcopy.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return
        case default
			call IWinClose(1) 
			call IFormGetMenu(501,ihcopt) 

			call IFormGetReal(502,padj_s) 
			call IFormGetReal(503,padj_h) 
			call IFormGetReal(504,padj_v) 

			select case (ihcopt)
			case (3) 
				i_hcdrv=1 
				hce='hpg' 
				call IGrHardCopySelect(1,i_hcdrv) 
			case (1)
				i_hcdrv=2 
				hce='ps' 
				call IGrHardCopySelect(1,i_hcdrv) 
				call IGrHardCopyOptions(1,int(756*padj_s)) 
				call IGrHardCopyOptions(2,int(540*padj_s)) 
				call IGrHardCopyOptions(3,int(-20+72*padj_h)) 
				call IGrHardCopyOptions(4,int(-20+72*padj_v)) 
				call IGrHardCopyOptions(22,0) 
			case (2) 
				i_hcdrv=2 
				hce='eps' 
				call IGrHardCopySelect(1,i_hcdrv) 
				call IGrHardCopyOptions(1,int(756*padj_s)) 
				call IGrHardCopyOptions(2,int(540*padj_s)) 
				call IGrHardCopyOptions(3,int(-20+72*padj_h)) 
				call IGrHardCopyOptions(4,int(-20+72*padj_v)) 
				call IGrHardCopyOptions(22,1) 
			case (4) 
				i_hcdrv=6 
				hce='pcx' 
				call IGrHardCopySelect(1,i_hcdrv) 
				call IGrHardCopyOptions(1,int(756*padj_s)) 
				call IGrHardCopyOptions(2,int(540*padj_s)) 
				call IGrHardCopyOptions(23,8) 
			case (5) 
				i_hcdrv=8 
				hce='dxf' 
				call IGrHardCopySelect(1,i_hcdrv) 
			end select
         
			call IFormGetMenu(505,i_orient)
			select case (i_orient)  
			case (1) 
				call IGrHardCopyOptions(5,1) 
			case (2) 
				call IGrHardCopyOptions(5,0) 
			end select 
            exit
        end select
    end do

end subroutine c_padj_form                                                          
!----------------------------------------------------------------------
subroutine plotter_plot(iopt) 
    use gb 
	implicit none 

	integer :: iopt
    character(1) :: str1 
    character(2) :: str2 

    if (iopt.eq.2) then 
        call IGrHardCopy(' ') 
    else 
        nplot=nplot+1 
        if(nplot.le.9) then 
            write(str1,'(i1)') nplot 
            call IGrHardCopy('pic'//str1//'.'//hce) 
        else 
            write(str2,'(i2)') nplot 
            call IGrHardCopy('pic'//str2//'.'//hce) 
        endif 
    endif 
    call IScreenSaveImage(gfile) 
    call do_screen_plot 
    call IGrHardCopy('S') 
    call IScreenLoadImage(gfile) 

end subroutine plotter_plot                                                         
!----------------------------------------------------------------------
subroutine screen_scale 
    use gb 
    sx=(sxmax-sxmin)/(gxmax-gxmin) 
    tx=sxmin-gxmin/(gxmax-gxmin)*(sxmax-sxmin) 
    sy=(symax-symin)/(gymax-gymin) 
    ty=symin-gymin/(gymax-gymin)*(symax-symin) 
    call IGrUnits(gxmin-(gxmax-gxmin)*sxmin/InfoScreen(4),  & 
    gymin-(gymax-gymin)*symin/InfoScreen(5),  & 
    gxmax+(gxmax-gxmin)*(InfoScreen(4)-sxmax)/InfoScreen  & 
    (4),  & 
    gymax+(gymax-gymin)*(InfoScreen(5)-symax)/InfoScreen  & 
    (5)) 
    xy_ratio= (gxmax-gxmin)/real(pixel_x) /  & 
    ((gymax-gymin)/real(pixel_y)) 

end subroutine screen_scale                                                         
!----------------------------------------------------------------------
subroutine plot_defaults 
    use gb 
	implicit none 

	real :: xrel, yrel, u_x, u_y

    !     Grid extent
    call grid_limits 

    !     Plotting extent (initially full screen)
    gxmin=xrel(0.) 
    gymin=yrel(0.) 
    gxmax=xrel(1.) 
    gymax=yrel(1.) 
    if(plan_view) then 
        u_x=(xmax-xmin)/pixel_x 
        u_y=(ymax-ymin)/pixel_y 
        if (u_x.gt.u_y) then 
            gymax=gymin+pixel_y*u_x*yfac 
            gxmax=gxmin+pixel_x*u_x 
        else 
            gymax=gymin+pixel_y*u_y*yfac 
            gxmax=gxmin+pixel_x*u_y 
        endif 
    endif 
    call screen_scale 
    cx=1.0 
    cy=cx*0.8 
    call IGrCharSize(cx,cy) 

    !     X-axis parameters
    xstart=xmin 
    xend=xmax 
    xinc=(xmax-xmin)/5.0 
    xax_y=yrel(-.01) 
    xtic=(ymax-ymin)*0.012 
    xaxtl_y=yrel(-.05) 
    xaxtl_sz=0.8 
    nfrmt_xaxtl=1 
    xax_label='X-axis label' 
    xaxl_x=xrel(.5) 
    xaxl_y=yrel(-.11) 
    xaxl_sz=0.8 

    !     Y-axis parameters
    ystart=ymin 
    yend=ymax 
    yinc=(ymax-ymin)/5.0 
    yax_x=xrel(-.01) 
    ytic=(xmax-xmin)*0.01 
    yaxtl_x=xrel(-.016) 
    yaxtl_sz=0.8 
    nfrmt_yaxtl=1 
    yax_label='Y-axis label' 
    yaxl_x=xrel(-.1) 
    yaxl_y=yrel(.5) 
    yaxl_sz=0.8 

    !     Title lines placement and size
    title_sz(1)=1.0 
    xtit(1)=xrel(0.5) 
    ytit(1)=yrel(1.2) 
    title_sz(2)=0.9 
    xtit(2)=xrel(0.5) 
    ytit(2)=yrel(1.13) 
    title_sz(3)=0.9 
    xtit(3)=xrel(0.5) 
    ytit(3)=yrel(1.06) 

    !     Company name placement, size
    xcomp=xrel(0.) 
    ycomp=yrel(-.15) 
    comp_sz=0.6 

    !     Date placement
    xdate=xrel(0.88) 
    ydate=yrel(-.15) 
    date_sz=0.6 

    !     Field data name placement, size
    xfld=xrel(0.) 
    yfld=yrel(1.10) 
    fld_marker_sz=0.4 
    fld_value_sz=0.8 
    fld_legend_sz=0.8 
    nfrmt_fld=2 

    !     Vector name placement, size
    xvec=xrel(0.3) 
    yvec=yrel(1.05) 
    vecl_sz=1.2 

    !     Flonet name placement, size
    xfirst=xrel(0.) 
    yfirst=yrel(1.10) 
    xsecond=xrel(0.) 
    ysecond=yrel(1.05) 
    flo_sz=0.5 

    !     Vector name placement, size
    xvec=xrel(0.2) 
    yvec=yrel(1.05) 
    vecl_sz=0.5 

    !     Property (node or element)
    xprop=xrel(1.15) 
    yprop=yrel(0.5) 
    propl_sz=0.8 
    propl_ang=90.0 
    nfrmt_np=3 
    nfrmt_ep=3 
    nfrmt_evec=9 

    !     Contour Legend parameters
    xcbar_min=xrel(1.01) 
    ycbar_min=yrel(.0) 
    xcbar_max=xrel(1.05) 
    ycbar_max=yrel(1.0) 
    cbartl_x=xrel(1.07) 
    cbarl_sz=0.7 
    nfrmt_cbar=2 

    !     Fill Legend parameters
    xfbar_min=xrel(1.01) 
    yfbar_min=yrel(.0) 
    xfbar_max=xrel(1.05) 
    yfbar_max=yrel(1.0) 
    fbartl_x=xrel(1.07) 
    fbarl_sz=0.7 
    nfrmt_fbar=1 

    !  Boundary condition formatting
    nfrmt_ft=3 
    nfrmt_st=7 
    nfrmt_tt=3 
    nfrmt_gen=6 

    !  Boundary condition label size
    bnl_sz=0.8 

end subroutine plot_defaults                                                        
!----------------------------------------------------------------------
subroutine restore_plot 
    use gb 
	implicit none 

    gxmin=o_gxmin 
    gxmax=o_gxmax 
    gymin=o_gymin 
    gymax=o_gymax 
    xtit(1)      =  o_xtit(1) 
    ytit(1)      =  o_ytit(1) 
    xstart       =  o_xstart 
    xend         =  o_xend 
    xinc         =  o_xinc 
    xax_y        =  o_xax_y 
    xaxl_x       =  o_xaxl_x 
    xaxl_y       =  o_xaxl_y 
    xtic         =  o_xtic 
    xaxtl_y      =  o_xaxtl_y 
    xaxtl_sz     =  o_xaxtl_sz 
    ystart       =  o_ystart 
    yend         =  o_yend 
    yinc         =  o_yinc 
    yax_x        =  o_yax_x 
    yaxl_x       =  o_yaxl_x 
    ytic         =  o_ytic 
    yaxl_y       =  o_yaxl_y 
    yaxtl_x      =  o_yaxtl_x 
    yaxtl_sz     =  o_yaxtl_sz 
    xcbar_min    =  o_xcbar_min 
    ycbar_min    =  o_ycbar_min 
    xcbar_max    =  o_xcbar_max 
    ycbar_max    =  o_ycbar_max 
    cbartl_x     =  o_cbartl_x 
    xfbar_min    =  o_xfbar_min 
    yfbar_min    =  o_yfbar_min 
    xfbar_max    =  o_xfbar_max 
    yfbar_max    =  o_yfbar_max 
    fbartl_x     =  o_fbartl_x 
    xvec         =  o_xvec 
    yvec         =  o_yvec 
    zoomed=.false. 
    call screen_scale 
    call do_screen_plot 

end subroutine restore_plot                                                         
!----------------------------------------------------------------------
subroutine zoom_plot 
    use gb 
	implicit none

    character*20 label1,label2 
    real(dr) :: xm,ym,xm2,ym2 
	real(dr) :: cur_dx, cur_dy
	real :: zoom_factor=0.5

	real :: gxrel, gyrel
	real :: tix, tiy 

	integer :: lm_key


    call ineventselect(0,1+2+8)     ! mouse down, up and move

	call IWinOpen(nwx,nwy,20,2) 
	
	do  ! return to start zoom 

		CALL InKeyEvent(KEY) 

		select case (key)
    
		case (f1_key)  
			call do_help('zoom.mse') 

		case (right_mouse_down)  
			exit 

		case (left_mouse_down) 
			xm=InfoGraphics(5) 
			ym=InfoGraphics(6) 
			xm2=xm 
			ym2=ym 

			call IGrPlotMode('e') 
			call IGrColourN(yellow) 
			call IGrCharJustify('c') 
			call IGrFillPattern(0,0,0) 

			do
				CALL InKeyEvent(lm_KEY) 

				select case (lm_key)
				case (mouse_move)  				! rubber rectangle
					call IMouseCursorHide 
					call IGrRectangle(sngl(xm),sngl(ym),sngl(xm2),sngl(ym2)) 
					xm2=InfoGraphics(5) 
					ym2=InfoGraphics(6) 
					xm2=xm2-mod(sngl(xm2),accx) 
					if(plan_view)then 
						ym2=(ym-(xm2-xm)*pixel_y/pixel_x*yfac) 
					else 
						ym2=(ym-(xm2-xm)/xy_ratio*pixel_y/pixel_x) 
					endif 
					ym2=ym2-mod(sngl(ym2),accy) 
					write(label1,frmt(nfrmt_gen)) xm2 
					write(label2,frmt(nfrmt_gen)) ym2 
					call IWinOutStringXY(1,1,label1) 
					call IWinOutStringXY(1,2,label2) 

					call IGrRectangle(sngl(xm),sngl(ym),sngl(xm2),sngl(ym2)) 

				case (left_mouse_up)  
					call IGrPlotMode('N') 
					if(.not. zoomed) then 
						o_gxmin=gxmin 
						o_gxmax=gxmax 
						o_gymin=gymin 
						o_gymax=gymax 
						o_xtit(1)   =xtit(1) 
						o_ytit(1)   =ytit(1) 
						o_xstart    =xstart 
						o_xend      =xend 
						o_xinc      =xinc 
						o_xax_y     =xax_y 
						o_xaxl_x    =xaxl_x 
						o_xaxl_y    =xaxl_y 
						o_xtic      =xtic 
						o_xaxtl_y   =xaxtl_y 
						o_xaxtl_sz  =xaxtl_sz 
						o_ystart    =ystart 
						o_yend      =yend 
						o_yinc      =yinc 
						o_yax_x     =yax_x 
						o_yaxl_x    =yaxl_x 
						o_yaxl_y    =yaxl_y 
						o_ytic      =ytic 
						o_yaxtl_x   =yaxtl_x 
						o_yaxtl_sz  =yaxtl_sz 
						o_xcbar_min =xcbar_min 
						o_ycbar_min =ycbar_min 
						o_xcbar_max =xcbar_max 
						o_ycbar_max =ycbar_max 
						o_cbartl_x  =cbartl_x 
						o_xfbar_min =xfbar_min 
						o_yfbar_min =yfbar_min 
						o_xfbar_max =xfbar_max 
						o_yfbar_max =yfbar_max 
						o_fbartl_x  =fbartl_x 
						o_xvec=xvec 
						o_yvec=yvec 
					endif 

					tix=(gxmax-gxmin)/100.0 
					tiy=(gymax-gymin)/100.0 
					if(abs(xm2-xm) < tix .or. abs(ym2-ym) < tiy) then
						cur_dx=(gxmax-gxmin)
						cur_dy=(gymax-gymin)
						gxmin=xm-cur_dx*zoom_factor/2.0
						gxmax=xm+cur_dx*zoom_factor/2.0
						gymin=ym-cur_dy*zoom_factor/2.0
						gymax=ym+cur_dy*zoom_factor/2.0
					else
						gxmin=min(sngl(xm),sngl(xm2)) 
						gxmax=max(sngl(xm),sngl(xm2)) 
						gymin=min(sngl(ym),sngl(ym2)) 
						gymax=max(sngl(ym),sngl(ym2))
					endif	 
					xtit(1)=gxrel(.5)
					ytit(1)=gyrel(1.15)
					xstart=gxmin
					xend=gxmax
					xinc=(gxmax-gxmin)/5.0
					xax_y=gyrel(-.0)
					xaxl_x=gxrel(.5)
					xaxl_y=gyrel(-.18)
					xtic=(gymax-gymin)*0.012
					xaxtl_y=gyrel(-.02)
					xaxtl_sz=0.8
					ystart=gymin
					yend=gymax
					yinc=(gymax-gymin)/5.0
					yax_x=gxrel(-.0)
					yaxl_x=gxrel(-.19)
					yaxl_y=gyrel(.5)
					ytic=(gxmax-gxmin)*0.01
					yaxtl_x=gxrel(-.02)
					yaxtl_sz=0.8
					xcbar_min=gxrel(1.07)
					ycbar_min=gyrel(0.)
					xcbar_max=gxrel(1.12)
					ycbar_max=gyrel(1.0)
					cbartl_x=gxrel(1.13)
					xfbar_min=gxrel(1.07)
					yfbar_min=gyrel(0.)
					xfbar_max=gxrel(1.12)
					yfbar_max=gyrel(1.0)
					fbartl_x=gxrel(1.13)
					xvec=gxrel(.2)
					yvec=gyrel(1.18)
					zoomed=.true. 
					call screen_scale 
					call do_screen_plot 
				    call IWinClose(1) 
					call IWinOpen(nwx,nwy,20,2) 
					exit
				end select

			end do
    
		case (mouse_move)  ! just report location 
			xm=InfoGraphics(5) 
			ym=InfoGraphics(6) 
			xm=xm-mod(sngl(xm),accx) 
			ym=ym-mod(sngl(ym),accy) 
			write(label1,frmt(nfrmt_gen)) xm 
			write(label2,frmt(nfrmt_gen)) ym 
			call IWinOutStringXY(1,1,label1) 
			call IWinOutStringXY(1,2,label2) 

		case (middle_mouse_down) ! zoom out by zoom_factor
				xm=InfoGraphics(5) 
				ym=InfoGraphics(6) 
				if(.not. zoomed) then 
					o_gxmin=gxmin 
					o_gxmax=gxmax 
					o_gymin=gymin 
					o_gymax=gymax 
					o_xtit(1)   =xtit(1) 
					o_ytit(1)   =ytit(1) 
					o_xstart    =xstart 
					o_xend      =xend 
					o_xinc      =xinc 
					o_xax_y     =xax_y 
					o_xaxl_x    =xaxl_x 
					o_xaxl_y    =xaxl_y 
					o_xtic      =xtic 
					o_xaxtl_y   =xaxtl_y 
					o_xaxtl_sz  =xaxtl_sz 
					o_ystart    =ystart 
					o_yend      =yend 
					o_yinc      =yinc 
					o_yax_x     =yax_x 
					o_yaxl_x    =yaxl_x 
					o_yaxl_y    =yaxl_y 
					o_ytic      =ytic 
					o_yaxtl_x   =yaxtl_x 
					o_yaxtl_sz  =yaxtl_sz 
					o_xcbar_min =xcbar_min 
					o_ycbar_min =ycbar_min 
					o_xcbar_max =xcbar_max 
					o_ycbar_max =ycbar_max 
					o_cbartl_x  =cbartl_x 
					o_xfbar_min =xfbar_min 
					o_yfbar_min =yfbar_min 
					o_xfbar_max =xfbar_max 
					o_yfbar_max =yfbar_max 
					o_fbartl_x  =fbartl_x 
					o_xvec=xvec 
					o_yvec=yvec 
				endif 

				cur_dx=(gxmax-gxmin)
				cur_dy=(gymax-gymin)
				gxmin=xm-cur_dx*zoom_factor*2.0
				gxmax=xm+cur_dx*zoom_factor*2.0
				gymin=ym-cur_dy*zoom_factor*2.0
				gymax=ym+cur_dy*zoom_factor*2.0

				xtit(1)=gxrel(.5)
				ytit(1)=gyrel(1.15)
				xstart=gxmin
				xend=gxmax
				xinc=(gxmax-gxmin)/5.0
				xax_y=gyrel(-.0)
				xaxl_x=gxrel(.5)
				xaxl_y=gyrel(-.18)
				xtic=(gymax-gymin)*0.012
				xaxtl_y=gyrel(-.02)
				xaxtl_sz=0.8
				ystart=gymin
				yend=gymax
				yinc=(gymax-gymin)/5.0
				yax_x=gxrel(-.0)
				yaxl_x=gxrel(-.19)
				yaxl_y=gyrel(.5)
				ytic=(gxmax-gxmin)*0.01
				yaxtl_x=gxrel(-.02)
				yaxtl_sz=0.8
				xcbar_min=gxrel(1.07)
				ycbar_min=gyrel(0.)
				xcbar_max=gxrel(1.12)
				ycbar_max=gyrel(1.0)
				cbartl_x=gxrel(1.13)
				xfbar_min=gxrel(1.07)
				yfbar_min=gyrel(0.)
				xfbar_max=gxrel(1.12)
				yfbar_max=gyrel(1.0)
				fbartl_x=gxrel(1.13)
				xvec=gxrel(.2)
				yvec=gyrel(1.18)
				zoomed=.true. 
				call screen_scale 
				call do_screen_plot 
				call IWinClose(1) 
				call IWinOpen(nwx,nwy,20,2) 
		endselect
	end do 
    call IWinClose(1) 

    call ineventselect(0,1+8)   ! mouse down and move 


end subroutine zoom_plot                                                            
!----------------------------------------------------------------------
real function xrel(rx) 
    use gb 
	implicit none 

	real :: rx

    xrel = xmin+(xmax-xmin)*rx 

end function xrel                                                                   
!----------------------------------------------------------------------
real function yrel(ry) 
    use gb 
	implicit none 

	real :: ry

    yrel = ymin+(ymax-ymin)*ry 

end function yrel                                                                   
!----------------------------------------------------------------------
real function gxrel(rx) 
    use gb 
	implicit none 

	real :: rx

    gxrel = gxmin+(gxmax-gxmin)*rx 

end function gxrel                                                                  
!----------------------------------------------------------------------
real function gyrel(ry) 
    use gb 
	implicit none 

	real :: ry

    gyrel = gymin+(gymax-gymin)*ry 

end function gyrel                                                                  
