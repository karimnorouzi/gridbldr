!----------------------------------------------------------------------
subroutine field_menu 
    use gb 
	implicit none

    logical same 

	integer :: iopt
	character(20) :: option_list(9)
	option_list=(/	'Add',  & 
					'Remove',  & 
					'Edit',  & 
					'Clear',  & 
					'Get field data',  & 
					'Save field data',  & 
					'Name',  & 
					'----------',  & 
					'Variogram' &
				/) 
     
    same=.true. 
    call plot_fld_data 
    call plot_fld_legend 
     

	iopt=1
	do
		call vmenu(option_list,9,nwx,nwy,'Field data','field.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			if(lin_sill.lt.1.e-20) then 
				lin_slope=1.0 
				lin_nugget=0.0 
				lin_sill=1.e10 
			endif 
			exit
		case (1)
			call add_fld_value 
			same=.false. 
		case (2)
			if(ndata.gt.0) then 
				call remove_fld_value 
				same=.false. 
			endif
		case (3)
			if(ndata.gt.0) then 
				call edit_fld_values 
				same=.false. 
			end if
		case (4)  
			ndata=0 
			call do_screen_plot 
			same=.false. 
		case (5)  
			call check_save_fld(same) 
			call read_fld_values 
			if(abort) cycle
			call do_screen_plot 
			same=.true. 
		case (6)  
			call save_fld_values 
			if(abort) cycle
			same=.true. 
		case (7)  
			call c_fld_form 
		case (9) 
			if(ndata.gt.0) then 
				call copy_fsplot 
				call vgm_menu 
				call restore_fsplot 
			end if
		end select
	end do
    
	if(.not. same) call check_save_fld(same) 

end subroutine field_menu                                                           
!----------------------------------------------------------------------
subroutine check_dup_fld 
    use gb 
	implicit none

	integer :: i, j
	real :: small = 1.e-37
    character*50 :: label1 

    call mess_laf 
    call IWinOpen(nwx,nwy,60,8) 
    call IWinOutCentre(2,'Checking for duplicate field data points') 
    call IWinOutCentre(4,'No errors so far') 
    !  search for duplicate nodes
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        do  j=i+1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
            if(abs(x(i)-x(j)).lt.small .and.  & 
            abs(y(i)-y(j)).lt.small) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
                write(label1,20) i,j 
                20          format('Nodes ',i5,' and ',i5,' have the same coordinates') 
                write(98,20) i,j 
                write(98,*) ' node    x     y' 
                write(98,*) i,x(i),y(i) 
                write(98,*) j,x(j),y(j) 
                call IWinOutCentre(4,label1) 
                call IWinOutCentre(6,'Press any key to continue') 
                call key_pause 
                !rgm             have_grid=.false.
            endif 
        end do 
    end do 
    call IWinClose(1) 

end subroutine check_dup_fld                                                        
!----------------------------------------------------------------------
subroutine vgm_menu 
    use gb 
	implicit none


    logical :: recalc,gendat_in 

	integer :: iopt
	character(9) :: option_list(3)
	option_list=(/	'Type', &
					'Bins', &
					'Residual' &
				 /)

    do_svgm=.true. 
    gendat_in=do_gendat 
    do_gendat=.false. 
    recalc=.true. 
    if(do_orig) then 
        title(2)='Original field data' 
        option_list(3)='Residual' 
        call calc_semivariogram(zd) 
    else 
        title(2)='Residual of field data' 
        option_list(3)='Original' 
        call calc_semivariogram(d_residual) 
    endif 
    call do_screen_plot 

	iopt=1
	do
		call vmenu(option_list,3,nwx,nwy,'Variogram','vgm_gen.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call svgm_menu 
			if(svgm_type.eq.5) exit 
			recalc=.true. 
		case (2)  
			call get_nvalue('Number of bins? ',nsvbin) 
			recalc=.true. 
		case (3) 
			if(svgm_type.lt.5) then 
				if(do_orig) then 
					do_orig=.false. 
					option_list(3)='Original' 
					title(2)='Residual of field data' 
				else 
					do_orig=.true. 
					option_list(3)='Residual' 
					title(2)='Original field data' 
				endif 
			end if
		end select

		if(do_orig) then 
			call calc_semivariogram(zd) 
		else 
			if(recalc) then 
				call calc_drift 
				if(abort) then 
					do_orig=.true. 
					option_list(3)='Residual' 
					title(2)='Original field data' 
					cycle 
				endif 
				recalc=.false. 
			endif 
			call calc_semivariogram(d_residual) 
		endif 
		call do_screen_plot 

    end do 

    do_svgm=.false. 
    do_gendat=gendat_in 

end subroutine vgm_menu                                                             
!----------------------------------------------------------------------
subroutine ed_xco_svgm 
    use gb 
	implicit none

	integer :: kexit
	real :: gxrel, gyrel
    external :: xco_svgm_form_chk 


    abort=.false. 
    svgm_type=5 
    if(xco_var.lt.1.e-20) then 
        xco_var=gyrel(.5) 
        xco_corx=gxrel(.1) 
        xco_cory=gyrel(.1) 
    endif 
     
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,11) 
    call IFormLoad('w',formdir(:frmlen)//'xco_svgm.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(501,xco_var,frmt(nfrmt_gen)) 
    call IFormPutReal(502,xco_corx,frmt(nfrmt_gen)) 
    call IFormPutReal(503,xco_cory,frmt(nfrmt_gen)) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,xco_svgm_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('xco_svgm.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IWinClose(1) 
			call IFormGetReal(501,xco_var) 
			call IFormGetReal(502,xco_corx) 
			call IFormGetReal(503,xco_cory) 
			varplus=xco_cory 
			exit
		end select
	end do

end subroutine ed_xco_svgm                                                          
!----------------------------------------------------------------------
subroutine xco_svgm_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk

    real xco_var_f,xco_corx_f,xco_cory_f 

	select case (ifield)
    case (501) 
        call IFormGetReal(501,xco_var_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.,frmt(nfrmt_gen)) 
        else if(xco_var_f.lt.0.) then 
            call warn_wait('Slope less than zero...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.,frmt(nfrmt_gen)) 
        else if(xco_var_f.gt.val_max) then 
            call warn_wait('Variance too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        else if(xco_var_f.le.0.) then 
            call warn_wait('Variance too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.e-20,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetReal(502,xco_corx_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(xco_corx_f.lt.0.) then 
            call warn_wait('X Corr. length less than zero...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,1.e-20,frmt(nfrmt_gen)) 
        else if(xco_corx_f.gt.val_max) then 
            call warn_wait('X Corr. length too big...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_max,frmt(nfrmt_gen)) 
        endif 
    case (503) 
        call IFormGetReal(503,xco_cory_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        else if(xco_cory_f.lt.0.) then 
            call warn_wait('Y Corr. length less than zero...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(502,1.e-20,frmt(nfrmt_gen)) 
        else if(xco_cory_f.gt.val_max) then 
            call warn_wait('Y Corr. length too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine xco_svgm_form_chk                                                    
!----------------------------------------------------------------------
subroutine move_exp_nugget 
    use gb 
	implicit none

	real :: o_exp_nugget 
	real :: gxrel, gyrel
	real :: xm, ym, xm2, ym2, ydiff

    o_exp_nugget=exp_nugget 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),gyrel(.5)) 
    xm=gxrel(.5) 
    ym=gyrel(.5) 
    ydiff=0.0 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			exp_nugget=o_exp_nugget+ydiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case(left_mouse_down)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N')
			exit
			 
		case(right_mouse_down) 
			exp_nugget=o_exp_nugget 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit
		endselect 
	
	end do
    
	call ed_exp_svgm 

end subroutine move_exp_nugget                                                      
!----------------------------------------------------------------------
subroutine move_exp_sill 
    use gb 
	implicit none

	real :: o_exp_sill
	real :: gxrel,  gyrel
	real :: xm, ym, xm2, ym2, ydiff

    o_exp_sill=exp_sill 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),min(exp_sill,gyrel(.5))) 
    xm=gxrel(.5) 
    ym=min(exp_sill,gyrel(.5)) 
    ydiff=0.0 

	do
		CALL InKeyEvent(KEY) 
    
		select case (key)

		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			exp_sill=o_exp_sill+ydiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case (left_mouse_down)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		case (right_mouse_down)  
			exp_sill=o_exp_sill 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit
		endselect 

	end do
    call ed_exp_svgm 

end subroutine move_exp_sill                                                        
!----------------------------------------------------------------------
subroutine move_exp_range 
    use gb 
	implicit none
	
	real :: o_exp_range
	real :: gxrel,  gyrel
	real :: xm, ym, xm2, ym2, xdiff
	 
    o_exp_range=exp_range 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(min(exp_range,gxrel(1.)),gyrel(.5)) 
    xm=min(exp_range,gxrel(1.)) 
    ym=gyrel(.5) 
    xdiff=0.0 

	do
		CALL InKeyEvent(KEY) 
    
		select case (key)

		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 
			xm2=max(InfoGraphics(5),gxrel(.00001)) 
			ym2=InfoGraphics(6) 
			xdiff=xm2-xm 
			exp_range=xm+xdiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 

		case (left_mouse_down)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		case (right_mouse_down)  
			exp_range=o_exp_range 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N')
			exit 
		end select 
	
	end do

    call ed_exp_svgm 

end subroutine move_exp_range                                                       
!----------------------------------------------------------------------
subroutine ed_exp_svgm 
    use gb 
	implicit none

	real :: gxrel,  gyrel

    external exp_svgm_form_chk 

	integer :: kexit
	integer, parameter :: mv_rng=36
	integer, parameter :: mv_nug=37
	integer, parameter :: mv_sil=38


    abort=.false. 
    svgm_type=3 
    if(exp_sill.lt.1.e-20) then 
        exp_range=gxrel(.5) 
        exp_nugget=0.0 
        exp_sill=gyrel(.5) 
    endif 
    call do_screen_plot 
     
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,13) 
    call IFormLoad('w',formdir(:frmlen)//'exp_svgm.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    if(exp_sill.lt.1.e-20) then 
        exp_range=gxrel(.5) 
        exp_nugget=0.0 
        exp_sill=gxmax 
    endif 
    call IFormPutReal(501,exp_range,frmt(nfrmt_gen)) 
    call IFormPutReal(502,exp_nugget,frmt(nfrmt_gen)) 
    call IFormPutReal(503,exp_sill,frmt(nfrmt_gen)) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,exp_svgm_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('exp_svgm.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case (mv_rng)
			call IWinClose(1) 
			call IFormGetReal(501,exp_range) 
			call IFormGetReal(502,exp_nugget) 
			call IFormGetReal(503,exp_sill) 
			call move_exp_range 
			exit
		case (mv_nug)
			call IWinClose(1) 
			call IFormGetReal(501,exp_range) 
			call IFormGetReal(502,exp_nugget) 
			call IFormGetReal(503,exp_sill) 
			call move_exp_nugget 
			exit
		case (mv_sil)
			call IWinClose(1) 
			call IFormGetReal(501,exp_range) 
			call IFormGetReal(502,exp_nugget) 
			call IFormGetReal(503,exp_sill) 
			call move_exp_sill 
			exit
		case default 
			call IWinClose(1) 
			call IFormGetReal(501,exp_range) 
			call IFormGetReal(502,exp_nugget) 
			call IFormGetReal(503,exp_sill) 
			varplus=exp_sill 
			exit
		end select
	end do

end subroutine ed_exp_svgm                                                          
!----------------------------------------------------------------------
subroutine exp_svgm_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk

    real exp_range_f,exp_nugget_f,exp_sill_f 

	select case (ifield)
    case (501) 
        call IFormGetReal(501,exp_range_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.,frmt(nfrmt_gen)) 
        else if(exp_range_f.lt.0.) then 
            call warn_wait('Slope less than zero...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.,frmt(nfrmt_gen)) 
        else if(exp_range_f.gt.val_max) then 
            call warn_wait('Slope too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetReal(502,exp_nugget_f) 
        call IFormGetReal(503,exp_sill_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(exp_nugget_f.lt.0.) then 
            call warn_wait('Nugget less than zero...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(exp_nugget_f.gt.exp_sill_f) then 
            call warn_wait('Nugget > sill...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,exp_sill_f,frmt(nfrmt_gen)) 
        endif 
    case (503) 
        call IFormGetReal(502,exp_nugget_f) 
        call IFormGetReal(503,exp_sill_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        else if(exp_sill_f.lt.exp_nugget_f) then 
            call warn_wait('Sill < nugget...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,exp_nugget_f,frmt(nfrmt_gen)) 
        else if(exp_sill_f.gt.val_max) then 
            call warn_wait('Sill too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine exp_svgm_form_chk                                                    
!----------------------------------------------------------------------
subroutine move_sph_nugget 
    use gb 
	implicit none

	real :: o_sph_nugget
	real :: gxrel,  gyrel
	real :: xm, ym, xm2, ym2, ydiff

    o_sph_nugget=sph_nugget 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),gyrel(.5)) 
    xm=gxrel(.5) 
    ym=gyrel(.5) 
    ydiff=0.0 

	do
		CALL InKeyEvent(KEY) 
    
		select case (key)

		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			sph_nugget=o_sph_nugget+ydiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case(left_mouse_down) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		case(right_mouse_down) 
			sph_nugget=o_sph_nugget 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N')
			exit 
		
		end select 
	
	end do

    call ed_sph_svgm 

end subroutine move_sph_nugget                                                      
!----------------------------------------------------------------------
subroutine move_sph_sill 
    use gb 
	implicit none

	real :: o_sph_sill
	real :: gxrel,  gyrel
	real :: xm, ym, xm2, ym2, ydiff

    o_sph_sill=sph_sill 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),min(sph_sill,gyrel(.5))) 
    xm=gxrel(.5) 
    ym=min(sph_sill,gyrel(.5)) 
    ydiff=0.0 

	do
		CALL InKeyEvent(KEY) 
    
		select case (key)

		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			sph_sill=o_sph_sill+ydiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case (left_mouse_down) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		case (right_mouse_down) 
			sph_sill=o_sph_sill 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		end select
		
	end do
		 
    call ed_sph_svgm 

end subroutine move_sph_sill                                                        
!----------------------------------------------------------------------
subroutine move_sph_range 
    use gb 
	implicit none

	real :: o_sph_range
	real :: gxrel,  gyrel
	real :: xm, ym, xm2, ym2, xdiff

    o_sph_range=sph_range 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(min(sph_range,gxrel(1.)),gyrel(.5)) 
    xm=min(sph_range,gxrel(1.)) 
    ym=gyrel(.5) 
    xdiff=0.0 

	do
		CALL InKeyEvent(KEY) 
    
		select case (key)

		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 
			xm2=max(InfoGraphics(5),gxrel(.00001)) 
			ym2=InfoGraphics(6) 
			xdiff=xm2-xm 
			sph_range=xm+xdiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 

		case (left_mouse_down)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N')
			exit
			 
		case (right_mouse_down)  
			sph_range=o_sph_range 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		end select
	
	end do
		 
    call ed_sph_svgm 

end subroutine move_sph_range                                                       
!----------------------------------------------------------------------
subroutine ed_sph_svgm 
    use gb 
	implicit none

	real :: gxrel,  gyrel
    external sph_svgm_form_chk 

	integer :: kexit
	integer, parameter :: mv_rng=36
	integer, parameter :: mv_nug=37
	integer, parameter :: mv_sil=38

    abort=.false. 

    svgm_type=2 
    if(sph_sill.lt.1.e-20) then 
        sph_range=gxrel(.5) 
        sph_nugget=0.0 
        sph_sill=gyrel(.5) 
    endif 
    call do_screen_plot 
     
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,13) 
    call IFormLoad('w',formdir(:frmlen)//'sph_svgm.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(501,sph_range,frmt(nfrmt_gen)) 
    call IFormPutReal(502,sph_nugget,frmt(nfrmt_gen)) 
    call IFormPutReal(503,sph_sill,frmt(nfrmt_gen)) 
    call IFormShow 
    ifinit = 501 


    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,sph_svgm_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('sph_svgm.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case (mv_rng)
			call IWinClose(1) 
			call IFormGetReal(501,sph_range) 
			call IFormGetReal(502,sph_nugget) 
			call IFormGetReal(503,sph_sill) 
            call move_sph_range 
			exit
		case (mv_nug)
			call IWinClose(1) 
			call IFormGetReal(501,sph_range) 
			call IFormGetReal(502,sph_nugget) 
			call IFormGetReal(503,sph_sill) 
            call move_sph_nugget 
			exit
		case (mv_sil)
			call IWinClose(1) 
			call IFormGetReal(501,sph_range) 
			call IFormGetReal(502,sph_nugget) 
			call IFormGetReal(503,sph_sill) 
            call move_sph_sill 
			exit
		case default 
			call IWinClose(1) 
			call IFormGetReal(501,sph_range) 
			call IFormGetReal(502,sph_nugget) 
			call IFormGetReal(503,sph_sill) 
			varplus=sph_sill 
			exit
		end select
	end do

end subroutine ed_sph_svgm                                                          
!----------------------------------------------------------------------
subroutine sph_svgm_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk

    real sph_range_f,sph_nugget_f,sph_sill_f 

	select case (ifield)
    case(501)  
        call IFormGetReal(501,sph_range_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.,frmt(nfrmt_gen)) 
        else if(sph_range_f.lt.0.) then 
            call warn_wait('Slope less than zero...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.,frmt(nfrmt_gen)) 
        else if(sph_range_f.gt.val_max) then 
            call warn_wait('Slope too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
   case (502)  
        call IFormGetReal(502,sph_nugget_f) 
        call IFormGetReal(503,sph_sill_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(sph_nugget_f.lt.0.) then 
            call warn_wait('Nugget less than zero...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(sph_nugget_f.gt.sph_sill_f) then 
            call warn_wait('Nugget > sill...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,sph_sill_f,frmt(nfrmt_gen)) 
        endif 
    case (503)  
        call IFormGetReal(502,sph_nugget_f) 
        call IFormGetReal(503,sph_sill_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        else if(sph_sill_f.lt.sph_nugget_f) then 
            call warn_wait('Sill < nugget...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,sph_nugget_f,frmt(nfrmt_gen)) 
        else if(sph_sill_f.gt.val_max) then 
            call warn_wait('Sill too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine sph_svgm_form_chk                                                    
!----------------------------------------------------------------------
subroutine move_lin_nugget 
    use gb 
	implicit none

	real :: o_lin_nugget
	real :: gxrel,  gyrel
	real :: xm, ym, xm2, ym2, ydiff

    o_lin_nugget=lin_nugget 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),gyrel(.5)) 
    xm=gxrel(.5) 
    ym=gyrel(.5) 
    ydiff=0.0 

	do
		CALL InKeyEvent(KEY) 
    
		select case (key)

		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			lin_nugget=o_lin_nugget+ydiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case (left_mouse_down) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit
					
		case (right_mouse_down) 
			lin_nugget=o_lin_nugget 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		end select
	
	end do

    call ed_lin_svgm 

end subroutine move_lin_nugget                                                      
!----------------------------------------------------------------------
subroutine move_lin_sill 
    use gb 
	implicit none

	real :: o_lin_sill
	real :: gxrel,  gyrel
	real :: xm, ym, xm2, ym2, ydiff

    o_lin_sill=lin_sill 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),min(lin_sill,gyrel(.5))) 
    xm=gxrel(.5) 
    ym=min(lin_sill,gyrel(.5)) 
    ydiff=0.0 

	do
		CALL InKeyEvent(KEY) 
    
		select case (key)

		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			lin_sill=o_lin_sill+ydiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case (left_mouse_down) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit 

		case (right_mouse_down) 
			lin_sill=o_lin_sill 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		end select
	
	end do	 
    
	call ed_lin_svgm 

end subroutine move_lin_sill                                                        
!----------------------------------------------------------------------
subroutine move_lin_slope 
    use gb 
	implicit none

	real :: o_lin_slope
	real :: gxrel,  gyrel
	real :: xm, ym, xm2, ym2, ydiff

    o_lin_slope=lin_slope 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),gyrel(.5)) 
    xm=gxrel(.5) 
    ym=gyrel(.5) 
    ydiff=0.0 

	do
		CALL InKeyEvent(KEY) 
    
		select case (key)

		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			if(ydiff.lt.0) then 
				lin_slope=max(0.,o_lin_slope*(1.0+ydiff/(gymax-gymin)*3.)) 
			else 
				lin_slope=o_lin_slope*(1.0+ydiff/(gymax-gymin)*10.) 
			endif 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case (left_mouse_down) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		case (right_mouse_down) 
			lin_slope=o_lin_slope 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		end select 
    
	end do

	call ed_lin_svgm 

end subroutine move_lin_slope                                                       
!----------------------------------------------------------------------
subroutine ed_lin_svgm 
    use gb 
	implicit none

	integer :: kexit
	integer, parameter :: mv_slp=36
	integer, parameter :: mv_nug=37
	integer, parameter :: mv_sil=38

    external lin_svgm_form_chk 

    abort=.false. 

    svgm_type=1 
    call do_screen_plot 
     
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,13) 
    call IFormLoad('w',formdir(:frmlen)//'lin_svgm.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    if(lin_sill.lt.1.e-20) then 
        lin_slope=(gymax-gymin)/(gxmax-gxmin) 
        lin_nugget=0.0 
        lin_sill=gxmax 
    endif 
    call IFormPutReal(501,lin_slope,frmt(nfrmt_gen)) 
    call IFormPutReal(502,lin_nugget,frmt(nfrmt_gen)) 
    call IFormPutReal(503,lin_sill,frmt(nfrmt_gen)) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,lin_svgm_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('lin_svgm.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case (mv_slp)
			call IWinClose(1) 
			call IFormGetReal(501,lin_slope) 
			call IFormGetReal(502,lin_nugget) 
			call IFormGetReal(503,lin_sill) 
            call move_lin_slope
			exit
		case (mv_nug)
			call IWinClose(1) 
			call IFormGetReal(501,lin_slope) 
			call IFormGetReal(502,lin_nugget) 
			call IFormGetReal(503,lin_sill) 
            call move_lin_nugget 
			exit
		case (mv_sil)
			call IWinClose(1) 
			call IFormGetReal(501,lin_slope) 
			call IFormGetReal(502,lin_nugget) 
			call IFormGetReal(503,lin_sill) 
            call move_lin_sill 
			exit
		case default 
			call IWinClose(1) 
			call IFormGetReal(501,lin_slope) 
			call IFormGetReal(502,lin_nugget) 
			call IFormGetReal(503,lin_sill) 
			varplus=lin_sill 
			return
		end select
    
	end do 

end subroutine ed_lin_svgm                                                          
!----------------------------------------------------------------------
subroutine lin_svgm_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk

    real lin_slope_f,lin_nugget_f,lin_sill_f 

	select case (ifield)
    case(501)  
        call IFormGetReal(501,lin_slope_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.,frmt(nfrmt_gen)) 
        else if(lin_slope_f.lt.0.) then 
            call warn_wait('Slope less than zero...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.,frmt(nfrmt_gen)) 
        else if(lin_slope_f.gt.val_max) then 
            call warn_wait('Slope too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case(502)  
        call IFormGetReal(502,lin_nugget_f) 
        call IFormGetReal(503,lin_sill_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(lin_nugget_f.lt.0.) then 
            call warn_wait('Nugget less than zero...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(lin_nugget_f.gt.lin_sill_f) then 
            call warn_wait('Nugget > sill...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,lin_sill_f,frmt(nfrmt_gen)) 
        endif 
    case(503)  
        call IFormGetReal(502,lin_nugget_f) 
        call IFormGetReal(503,lin_sill_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        else if(lin_sill_f.lt.lin_nugget_f) then 
            call warn_wait('Sill < nugget...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,lin_nugget_f,frmt(nfrmt_gen)) 
        else if(lin_sill_f.gt.val_max) then 
            call warn_wait('Sill too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine lin_svgm_form_chk                                                    
!----------------------------------------------------------------------
subroutine check_save_fld(same) 
    use gb 
	implicit none

    logical same 
    if(.not. same) then 
        if(yesno(' Save changes to field data? ',1)) then 
            call save_fld_values 
        endif 
    endif 

end subroutine check_save_fld                                                       
!----------------------------------------------------------------------
subroutine read_fld_values 
    use gb 
	implicit none

	integer :: i, j, itrunc, nsize, ncount, new_ndata, len
    character*20 nstr 
    logical, ALLOCATABLE :: dup(:) ! flag fld array
    real(dr) x1,y1,x2,y2 

	integer :: nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
    character(80) :: dummy 
     
    abort=.false. 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,'*.fld',file_list,nfil) !fred .fld assumed field data extension
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No field data files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'field data file arrays') 
    do i=1,nfil 
        itrunc=index(file_list(i),'.fld')-1 
        prefix_list(i)=file_list(i)(:itrunc) 
    end do 
     
    ifil_old=ifil
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Field data files ','field.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
		return
	case default
		cur_fld_name=file_list(ifil)(:itrunc) 
		cur_fld_file=file_list(ifil) 
    end select

    !		deallocate existing field data arrays
    deallocate(xd,yd,zd,d_drift,d_residual) 
     
    open(8,file=cur_fld_file,form='formatted') 
    read(8,'(a)') dummy 
    read(8,*) ndata 
    nsize=ndata+1000 ! in case they want to add points
    allocate(xd(nsize),yd(nsize),zd(nsize),d_drift(nsize),  & 
    d_residual(nsize),dup(nsize),stat=ialloc) 
    call check_alloc(ialloc,'Field data arrays') 
    call message(' Reading file '//cur_fld_file) 
     
    ncount=0 
    do  i=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        read(8,*) xd(i),yd(i),zd(i) 
        ncount=ncount+1 
        if(ncount.eq.10000) then 
            call IWinClose(1) 
            write(nstr,'(i10)') i 
            call message(' Points read: '//nstr) 
            ncount=0 
        endif  
	end do
    read(8,*,end=40) svgm_type, xsd, ysd, npmax, npmin, nsvbin 
    read(8,*) lin_slope, lin_nugget, lin_sill 
    read(8,*) sph_range, sph_nugget, sph_sill 
    read(8,*) exp_range, exp_nugget, exp_sill 
    read(8,*) gau_range, gau_nugget, gau_sill 
    read(8,*) xco_var, xco_corx, xco_cory 
    read(8,*) do_orig 
    do  i=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
        read(8,*) d_residual(i)  
	end do
	40	close(8) 
    call IWinClose(1) 
             
    !		flag points with identical x,y coordinates
    dup(:)=.false. 
    ncount=0 
    new_ndata=ndata 
    call message(' Check for duplicate points') 
    do i=1,ndata-1 
        x1=xd(i) 
        y1=yd(i) 
        j=i+1 
        check_loop: do 
            x2=xd(j) 
            y2=yd(j) 
            if(.not. dup(j)) then 
                if(abs(x1-x2).lt.1.e-37 .and.  & 
                abs(y1-y2).lt.1.e-37) then ! same coords                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
                    dup(j)=.true. 
                    new_ndata=new_ndata-1 
                    exit check_loop 
                end if	 
            endif 
            j=j+1 
            if(j>=ndata) exit check_loop 
        end do check_loop 
    end do			 
    if(new_ndata /= ndata) then 
        len=len_trim(cur_fld_file) 
        open(98,file=cur_fld_file(:len)//'.dups_flagged',  & 
        status='unknown') 
        write(98,*) '#      X                Y              Z' 
         
        open(97,file=cur_fld_file(:len)//'.dups_removed',  & 
        status='unknown') 
        write(97,'(a)') cur_fld_name 
        write(97,*) new_ndata 
         
         
        do i=1,ndata 
            if(dup(i)) then 
                write(98,*) 'dup',i,xd(i),yd(i),zd(i) 
            else 
                write(98,*) '   ',i,xd(i),yd(i),zd(i) 
                write(97,*) xd(i),yd(i),zd(i) 
            endif 
        end do 
        close(98) 
        close(97) 
         
        call message(' See '//cur_fld_file(:len)//'.dups_flagged') 
        call key_pause 
        call IWinClose(1) 
         
    endif 
    call IWinClose(1) 
    deallocate(dup) 
             
    if(svgm_type.eq.1) then 
        varplus=lin_sill 
    else if(svgm_type.eq.2) then 
        varplus=sph_sill 
    else if(svgm_type.eq.3) then 
        varplus=exp_sill 
    else if(svgm_type.eq.4) then 
        varplus=gau_sill 
    else if(svgm_type.eq.5) then 
        varplus=xco_var 
    endif 

end subroutine read_fld_values 
!----------------------------------------------------------------------
subroutine save_fld_values 
    use gb 
	implicit none

	integer :: i, len
     
    abort=.false. 
    
	do 
		call get_pname('File name',cur_fld_name) 
		if(abort) return 
     
		len=iactuallength(cur_fld_name) 
		cur_fld_file=cur_fld_name(:len)//'.fld' 
     
		inquire(file=cur_fld_file,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if

	end do
     
    CALL message(' Saving '//cur_fld_file) 
    open(8,file=cur_fld_file,form='formatted') 
    write(8,'(a)') cur_fld_name 
    write(8,*) ndata,' ! # of field values'
    do i=1,ndata 
        write(8,*) xd(i),yd(i),zd(i) 
    end do 
    write(8,*) svgm_type, xsd, ysd, npmax, npmin,nsvbin 
    write(8,*) lin_slope, lin_nugget, lin_sill 
    write(8,*) sph_range, sph_nugget, sph_sill 
    write(8,*) exp_range, exp_nugget, exp_sill 
    write(8,*) gau_range, gau_nugget, gau_sill 
    write(8,*) xco_var, xco_corx, xco_cory 
    write(8,*) do_orig 
    do  i=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
        write(8,*) d_residual(i) 
    end do 
    close(8) 
    call IWinClose(1) 

end subroutine save_fld_values                                                      
!----------------------------------------------------------------------
subroutine add_fld_value ! fred allocation problem can't add data
    use gb 
	implicit none

	real :: value

    logical :: right 
    real(dr) xm,ym 
    !
    if(ndata.eq.0) then 
        value=1.0 
    else 
        value=zd(ndata) 
    endif 
    
	do 
		call mouse_show_read(xm,ym,right,'fdadd.mse') 
		if(right) exit 
		
		call IMouseCursorHide 
		call get_value('Field data value? ',value,frmt(nfrmt_fld)) 
		ndata=ndata+1 
		xd(ndata)=xm ! fred need to allcate space first
		yd(ndata)=ym 
		zd(ndata)=value 
		call plot_fld_data_point(ndata) 
		if(ndata.eq.1) then 
			call plot_fld_legend 
		endif 
    end do

end subroutine add_fld_value                                                        
!----------------------------------------------------------------------
subroutine remove_fld_value 
    use gb 
	implicit none

	integer :: i, ncol_old, ncol_old2
	real :: dist_min, f1

    integer p_node 
    logical :: right 
    real(dr) xm,ym 

    do
		call mouse_show_read(xm,ym,right,'fdrem.mse') 
		if(right) return 
        
		call IMouseCursorHide 
        
        dist_min=1.0e20 
        do i=1,ndata
			f1=SQRT((xm-xd(i))**2+(ym-yd(i))**2) 
			if(f1.lt.dist_min) then 
				p_node=i 
				dist_min=f1 
			endif 
		end do
        
		ncol_old=ncol_fldm 
        ncol_old2=ncol_fldn 
        ncol_fldm=black 
        ncol_fldn=black 
        call plot_fld_data_point(p_node) 
        ncol_fldm=ncol_old 
        ncol_fldn=ncol_old2 
        do  i=p_node,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
            xd(i)=xd(i+1) 
            yd(i)=yd(i+1) 
            zd(i)=zd(i+1) 
        end do 
        ndata=ndata-1 
        if(ndata.eq.0) then 
            call plot_fld_legend 
        endif 

	end do

end subroutine remove_fld_value                                                     
!----------------------------------------------------------------------
subroutine edit_fld_values 
    use gb 
	implicit none

	integer :: i, ncol_old, ncol_old2
	real :: dist_min, f1

    integer p_node 
    logical :: right 
    real(dr) xm,ym 

    do
		call mouse_show_read(xm,ym,right,'fded.mse') 
		if(right) return

        call IMouseCursorHide 
        dist_min=1.0e20 

        do i=1,ndata
			f1=SQRT((xm-xd(i))**2+(ym-yd(i))**2) 
			if(f1.lt.dist_min) then 
				p_node=i 
				dist_min=f1 
			endif 
		end do

        ncol_old=ncol_fldm 
        ncol_old2=ncol_fldn 
        ncol_fldm=black 
        ncol_fldn=black 
        call plot_fld_data_point(p_node) 
        ncol_fldm=ncol_old 
        ncol_fldn=ncol_old2 
        call get_value('Field data value? ',zd(p_node),frmt(nfrmt_fld)) 
        call plot_fld_data_point(p_node) 

	end do

end subroutine edit_fld_values                                                      
!----------------------------------------------------------------------
subroutine c_fld_form 
    use gb 
	implicit none

	integer :: kexit
	integer, parameter :: mv_name=27

    external c_fld_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,23) 
    call IFormLoad('w',formdir(:frmlen)//'field.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutString(501,cur_fld_name) 
     
    call iplt_set(iplt,do_fld_marker) ! markers
    call IFormPutMenu(508,yn,2,iplt) 
    call IFormPutReal(509,fld_marker_sz,frmt(nfrmt_gen)) 
     
     
    call iplt_set(iplt,do_fld_value) ! values
    call IFormPutMenu(504,yn,2,iplt) 
    call IFormPutReal(505,fld_value_sz,frmt(nfrmt_gen)) 
    call IFormPutMenu(506,frmt,11,nfrmt_fld) 
    call IFormPopUpMenu(506,11) 
     
    call iplt_set(iplt,do_fld_legend) ! legend
    call IFormPutMenu(502,yn,2,iplt) 
    call IFormPutReal(503,fld_legend_sz,frmt(nfrmt_gen)) 
     
     
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,c_fld_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('field.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case (mv_name)
			call IWinClose(1) 
			call IFormGetString(501,cur_fld_name) 
			call IFormGetMenu(508,iplt) 
			call flag_set(iplt,do_fld_marker) 
			call IFormGetReal(509,fld_marker_sz) 
         
			call IFormGetMenu(504,iplt) 
			call flag_set(iplt,do_fld_value) 
			call IFormGetReal(505,fld_value_sz) 
			call IFormGetMenu(506,nfrmt_fld) 
         
			call IFormGetMenu(502,iplt) 
			call flag_set(iplt,do_fld_legend) 
			call IFormGetReal(503,fld_legend_sz) 
			call move_fld_legend 
		case default 
			call IWinClose(1) 
			call IFormGetString(501,cur_fld_name) 
			call IFormGetMenu(508,iplt) 
			call flag_set(iplt,do_fld_marker) 
			call IFormGetReal(509,fld_marker_sz) 
         
			call IFormGetMenu(504,iplt) 
			call flag_set(iplt,do_fld_value) 
			call IFormGetReal(505,fld_value_sz) 
			call IFormGetMenu(506,nfrmt_fld) 
         
			call IFormGetMenu(502,iplt) 
			call flag_set(iplt,do_fld_legend) 
			call IFormGetReal(503,fld_legend_sz) 
			call do_screen_plot 
		end select
	end do	 

end subroutine c_fld_form                                                           
!----------------------------------------------------------------------
subroutine c_fld_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: fld_marker_sz_f, fld_legend_sz_f, fld_value_sz_f

    select case (ifield)
	case(508)  
        call IFormGetReal(508,fld_marker_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=508 
            call IFormPutReal(508,1.0,frmt(nfrmt_gen)) 
        else if(fld_marker_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Field data marker size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,.1,frmt(nfrmt_gen)) 
        endif 
    case(503)  
        call IFormGetReal(503,fld_legend_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,1.0,frmt(nfrmt_gen)) 
        else if(fld_legend_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Field data legend size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,.1,frmt(nfrmt_gen)) 
        endif 
    case (505)  
        call IFormGetReal(505,fld_value_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,1.0,frmt(nfrmt_gen)) 
        else if(fld_value_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Field data value size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,.1,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine c_fld_form_chk                                                       
!----------------------------------------------------------------------
subroutine plot_fld_data 
    use gb 
	implicit none

	integer :: i

    if(ndata.le.0) return 
     
    !  set up and display default values
    do  i=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
        call plot_fld_data_point(i) 
    end do 

end subroutine plot_fld_data                                                        
!----------------------------------------------------------------------
subroutine plot_fld_data_point(i) 
    use gb 
	implicit none

	integer :: i
	real :: sunit

    call IGrFillPattern(1,0,0) 
    sunit=(gxmax-gxmin)/100.0 
    call IGrCharSize(cx*fld_marker_sz,cy*fld_marker_sz*.75) 
    call IGrColourN(ncol_fldm) 
    if(do_fld_marker) call IGrMarker(sngl(xd(i)),sngl(yd(i)),1) 
    call IGrCharJustify('L') 
    if(do_fld_value) call plabel(zd(i),sngl(xd(i)+sunit),sngl(yd(i)),  & 
    nfrmt_fld,fld_value_sz,ncol_fldv) 

end subroutine plot_fld_data_point                                                  
!----------------------------------------------------------------------
subroutine plot_fld_legend 
    use gb 
	implicit none

	real :: zdum, sunit

    if(.not. do_fld_legend) return 
     
    call IGrFillPattern(1,0,0) 
    sunit=(gxmax-gxmin)/100.0 
    call IGrCharSize(cx*fld_marker_sz,cy*fld_marker_sz*.75) 
    call IGrColourN(ncol_fldm) 
    call IGrMarker(xfld,yfld,1) 
    call IGrCharJustify('L') 
    zdum=1.0 
    if(do_fld_value) call plabel(zdum,xfld+sunit,yfld,nfrmt_fld,  & 
    fld_value_sz,ncol_fldv) 
    call IGrColourN(ncol_fldn) 
    call IGrCharSize(cx*fld_legend_sz,cy*fld_legend_sz) 
    call IGrCharOutRel('  '//cur_fld_name) 

end subroutine plot_fld_legend                                                      
!----------------------------------------------------------------------
subroutine move_fld_legend 
    use gb 
	implicit none

	integer :: ncol_old_fldn, ncol_old_fldm, ncol_old_fldv

    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xfld 
		ym=yfld 
		call IMouseCursorXYG(xfld,yfld) 

		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if (right) return

        call IGrPlotMode('N') 
        ncol_old_fldn=ncol_fldn 
        ncol_old_fldm=ncol_fldm 
        ncol_old_fldv=ncol_fldv 
        ncol_fldn=black 
        ncol_fldm=black 
        ncol_fldv=black 
        call plot_fld_legend 
        xfld=xm2 
        yfld=ym2 
        ncol_fldn=ncol_old_fldn 
        ncol_fldm=ncol_old_fldm 
        ncol_fldv=ncol_old_fldv 
        call plot_fld_legend 
        saved=.false. 

	end do

end subroutine move_fld_legend                                                      
!----------------------------------------------------------------------
subroutine set_svgm_plot 
    use gb 
	implicit none

	real :: gxrel, gyrel

    gxmin=dlag_min 
    !      gxmax=max(dlag_max,dlag_min+1.)
    gxmax=dlag_max 
    gymin=delz_min 
    !      gymax=max(delz_max,delz_min+1.)
    gymax=delz_max 
    !
    xstart=dlag_min 
    xend=dlag_max 
    xinc=(dlag_max-dlag_min)/5.0 
    xax_label='Lag distance' 
    xax_y=gyrel(0.) 
    xaxl_x=gxrel(.5) 
    xaxl_y=gyrel(-.1) 
    xaxl_sz=0.8 
    xtic=(delz_max-delz_min)*0.012 
    xaxtl_y=gyrel(-.04) 
    xaxtl_sz=0.8 
    ystart=delz_min 
    yend=delz_max 
    yax_label='Semivariance' 
    yinc=(delz_max-delz_min)/5.0 
    yax_x=gxrel(0.) 
    yaxl_x=gxrel(-.13) 
    yaxl_y=gyrel(.5) 
    yaxl_sz=0.8 
    ytic=(dlag_max-dlag_min)*0.01 
    yaxtl_x=gxrel(-.016) 
    yaxtl_sz=0.8 
    xtit(1)=gxrel(0.5) 
    ytit(1)=gyrel(1.2) 
    title(1)=cur_fld_name 
    do_title(1)=.true. 
    title_sz(1)=0.9 
    do_title(2)=.true. 
    title_sz(2)=0.9 
    xtit(2)=gxrel(0.5) 
    ytit(2)=gyrel(1.13) 
     
    call screen_scale 
    if(lin_sill.lt.1.e-20) then 
        lin_slope=(gymax-gymin)/(gxmax-gxmin) 
        lin_nugget=0.0 
        lin_sill=gxmax 
    endif 

end subroutine set_svgm_plot                                                        
!----------------------------------------------------------------------
subroutine copy_fsplot 
    use gb 
	implicit none

    open(8,file='fs.tmp',status='unknown',form='unformatted') 
     
    write(8) gxmin,gxmax,gymin,gymax 
    write(8) xstart,xend,xinc 
    write(8) xax_label 
    write(8) xax_y,xaxl_x,xaxl_y,xaxl_sz,xtic 
    write(8) xaxtl_y,xaxtl_sz 
    write(8) ystart,yend,yinc 
    write(8) yax_label 
    write(8) yax_x,yaxl_x,yaxl_y,yaxl_sz,ytic 
    write(8) yaxtl_x,yaxtl_sz 
    write(8) xtit(1),ytit(1) 
    write(8) title(1) 
    write(8) do_title(1) 
    write(8) title_sz(1) 
    write(8) xtit(2),ytit(2) 
    write(8) title(2) 
    write(8) do_title(2) 
    write(8) title_sz(2) 
    close(8) 

end subroutine copy_fsplot                                                          
!----------------------------------------------------------------------
subroutine restore_fsplot 
    use gb 
	implicit none

    open(8,file='fs.tmp',status='unknown',form='unformatted') 
    read(8) gxmin,gxmax,gymin,gymax 
    read(8) xstart,xend,xinc 
    read(8) xax_label 
    read(8) xax_y,xaxl_x,xaxl_y,xaxl_sz,xtic 
    read(8) xaxtl_y,xaxtl_sz 
    read(8) ystart,yend,yinc 
    read(8) yax_label 
    read(8) yax_x,yaxl_x,yaxl_y,yaxl_sz,ytic 
    read(8) yaxtl_x,yaxtl_sz 
    read(8) xtit(1),ytit(1) 
    read(8) title(1) 
    read(8) do_title(1) 
    read(8) title_sz(1) 
    read(8) xtit(2),ytit(2) 
    read(8) title(2) 
    read(8) do_title(2) 
    read(8) title_sz(2) 
    close(8) 
     
    call IOsDeleteFile('fs.tmp') 
     
    call screen_scale 
    call do_screen_plot 

end subroutine restore_fsplot                                                       
!----------------------------------------------------------------------
subroutine gaussj(a,n,np,b,ierr) 
	implicit none

    ! this solver is taken directly from 'numerical recipes', page 28.
    ! it uses gauss-jordan elimination with full pivoting.

	integer :: i, j, k, l, ll, np, ierr, n, irow, icol 
	real :: big, dum, pivinv
    integer, parameter :: nmax=503 
    character*5 string 
    real :: a(np,np),b(np) 
    integer :: ipiv(nmax),indxr(nmax),indxc(nmax) 
    
	ierr=0 
    do  j=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        ipiv(j)=0 
    end do 
    do  i=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        big=0. 
        do  j=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
            if(ipiv(j).ne.1) then 
                do  k=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
                    if(ipiv(k).eq.0) then 
                        if(abs(a(j,k)).ge.big) then 
                            big=abs(a(j,k)) 
                            irow=j 
                            icol=k 
                        endif 
                    else if (ipiv(k).gt.1) then 
                        write(string,'(i10)') ipiv(k) 
                        call range_error('singular matrix ',  & 
                        '  ',  & 
                        string) 
                        return 
                    endif 
                end do 
            endif 
        end do 
        ipiv(icol)=ipiv(icol)+1 
        if(irow.ne.icol) then 
            do  l=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
                dum=a(irow,l) 
                a(irow,l)=a(icol,l) 
                a(icol,l)=dum 
            end do 
            dum=b(irow) 
            b(irow)=b(icol) 
            b(icol)=dum 
        endif 
        indxr(i)=irow 
        indxc(i)=icol 
        if(a(icol,icol).eq.0.) then 
            write(string,'(i5)') icol 
            call range_error(' Zero pivot at column ',  & 
            ' ',  & 
            string) 
            ierr=1 
            return 
        endif 
        pivinv=1./a(icol,icol) 
        a(icol,icol)=1. 
        do  l=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
            a(icol,l)=a(icol,l)*pivinv 
        end do 
        b(icol)=b(icol)*pivinv 
        do  ll=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            if(ll.ne.icol) then 
                dum=a(ll,icol) 
                a(ll,icol)=0. 
                do  l=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
                    a(ll,l)=a(ll,l)-a(icol,l)*dum 
                end do 
                b(ll)=b(ll)-b(icol)*dum 
            endif 
        end do 
    end do 
    do  l=n,1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        if(indxr(l).ne.indxc(l)) then 
            do  k=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
                dum=a(k,indxr(l)) 
                a(k,indxr(l))=a(k,indxc(l)) 
                a(k,indxc(l))=dum 
            end do 
        endif 
    end do 

end subroutine gaussj                                                               
!----------------------------------------------------------------------
subroutine svgm_menu 
    use gb 
	implicit none

	integer :: iopt
	character(14) :: option_list(5)
	option_list=(/	'Linear', &
					'Spherical', &
					'Exponential', &
					'Gaussian',  & 
					'X-corr' &
				/) 

	iopt=svgm_type 
	do
		call vmenu(option_list,5,nwx,nwy,'Variogram type','vgm_type.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
	        call ed_lin_svgm 
		case(2) 
			call ed_sph_svgm 
		case(3) 
			call ed_exp_svgm 
		case(4) 
			call ed_gau_svgm 
		case(5) 
			svgm_type=5 
			call ed_xco_svgm 
			varplus=xco_var 
		end select
		call do_screen_plot 
	end do

end subroutine svgm_menu                                                            
!----------------------------------------------------------------------
real function svgm_val(xdd,ydd) 
    use gb 
	implicit none

	real(dr) :: d, xdd, ydd

    select case (svgm_type)
	case (1) ! linear
        d=sqrt(xdd**2+ydd**2) 
        svgm_val=lin_slope*d+lin_nugget 
        if(svgm_val.gt.lin_sill) svgm_val=lin_sill 
        !
    case (2)  ! spherical
        d=sqrt(xdd**2+ydd**2) 
        svgm_val=sph_sill*(3./2.*d/sph_range-.5*(d/sph_range)**3)+  & 
        sph_nugget 
        if(d.gt.sph_range) svgm_val=sph_sill+sph_nugget 
        !
    case (3) ! exponential normal
        d=sqrt(xdd**2+ydd**2) 
        svgm_val=exp_sill*(1.-exp(-d/exp_range))+exp_nugget 
        !
    case (4)  ! gaussian
        d=sqrt(xdd**2+ydd**2) 
        svgm_val=gau_sill*(1.-exp(-(d/gau_range)**2))+gau_nugget 
        !
    case (5) ! exponential with correlation lengths
        svgm_val=xco_var*  & 
        (1-exp(-sqrt(xdd**2/xco_corx**2+ydd**2/xco_cory**2))) 
        !
    end select

end function svgm_val                                                               
!----------------------------------------------------------------------
subroutine krig_drift(x1,y1,prop,drft,resid) 
    use gb 
	implicit none

	integer :: i, j, npfound, nequn, ierr
    real(dr) :: xdd, ydd 
	real :: svgm_val, drft, resid, prop

    real coeff_m(maxmat,maxmat),fd(maxmat) 
    real,    ALLOCATABLE :: dist(:)	! local work array
    integer, ALLOCATABLE :: ndp(:)		! local work array
    real(dr) x1,y1 
     
    allocate(dist(ndata),ndp(ndata),stat=ialloc) 
    call check_alloc(ialloc,'Krige work arrays') 
     
    !     Pick closest field points for kriging.
    npfound=0 
    do  i=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        dist(i)=sqrt(((xd(i)-x1)*ysd/xsd)**2+((yd(i)-y1))**2) 
        if(dist(i).le.ysd) then 
            npfound=npfound+1 
        endif 
    end do 

    if(npfound.gt.npmax) then 
        npfound=npmax 
    else if(npfound.lt.npmin) then 
        npfound=npmin 
    endif 
    if(npfound.lt.ndata) then 
        call indexx3(ndata,dist,ndp) 
    else 
        do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
            ndp(i)=i 
        end do 
    endif 

    !    set the number of equations to solve
    nequn = 1 
	select case (kdrift)
	case (1) 
        nequn = 3 
    case (2) 
        nequn = 6 
    case (3) 
        nequn = 10 
    end select 

!    write(99,*) 'krig_drift' 
    !     Form the coefficient matrix (left hand side)
    do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
!        write(99,*) ndp(i),xd(ndp(i)),yd(ndp(i)),zd(ndp(i)) 
         
        do  j=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
            xdd=xd(ndp(i))-xd(ndp(j)) 
            ydd=yd(ndp(i))-yd(ndp(j)) 
            coeff_m(i,j)=svgm_val(xdd,ydd) 
        end do 
    end do 
    !
    do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
        coeff_m(i,npfound+1)=1.0 
        coeff_m(npfound+1,i)=1.0 
        if(kdrift.gt.0) then 
            coeff_m(i,npfound+2)=xd(ndp(i))-x1 
            coeff_m(i,npfound+3)=yd(ndp(i))-y1 
            coeff_m(npfound+2,i)=xd(ndp(i))-x1 
            coeff_m(npfound+3,i)=yd(ndp(i))-y1 
        endif 
        if(kdrift.gt.1) then 
            coeff_m(i,npfound+4)=(xd(ndp(i))-x1)**2 
            coeff_m(i,npfound+5)=(yd(ndp(i))-y1)**2 
            coeff_m(i,npfound+6)=(yd(ndp(i))-y1)*(xd(ndp(i))-x1) 
            coeff_m(npfound+4,i)=(xd(ndp(i))-x1)**2 
            coeff_m(npfound+5,i)=(yd(ndp(i))-y1)**2 
            coeff_m(npfound+6,i)=(yd(ndp(i))-y1)*(xd(ndp(i))-x1) 
        endif 
        if(kdrift.gt.2) then 
            coeff_m(i,npfound+7)=(xd(ndp(i))-x1)**3 
            coeff_m(i,npfound+8)=(yd(ndp(i))-y1)**3 
            coeff_m(i,npfound+9)=(yd(ndp(i))-y1)*((xd(ndp(i))-x1)**2) 
            coeff_m(i,npfound+10)=((yd(ndp(i))-y1)**2)*(xd(ndp(i))-x1) 
            coeff_m(npfound+7,i)=(xd(ndp(i))-x1)**3 
            coeff_m(npfound+8,i)=(yd(ndp(i))-y1)**3 
            coeff_m(npfound+9,i)=(yd(ndp(i))-y1)*((xd(ndp(i))-x1)**2) 
            coeff_m(npfound+10,i)=((yd(ndp(i))-y1)**2)*(xd(ndp(i))-x1) 
        endif 
    end do 
    do  i=npfound+1,npfound+3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        do  j=npfound+1,npfound+3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
            coeff_m(i,j)=0.0 
        end do 
    end do 

    !     Form the right hand side
    do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
        fd(i)=varplus 
    end do 
    fd(npfound+1)=1.0 
    fd(npfound+2)=0.0 
    fd(npfound+3)=0.0 
    fd(npfound+4)=0.0 
    fd(npfound+5)=0.0 
    fd(npfound+6)=0.0 
    fd(npfound+7)=0.0 
    fd(npfound+8)=0.0 
    fd(npfound+9)=0.0 
    fd(npfound+10)=0.0 
    !
    call gaussj(coeff_m,npfound+nequn,maxmat,fd,ierr) 
    drft=0.0 
    do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
        drft=drft+fd(i)*zd(ndp(i)) 
    end do 
    resid=prop-drft 
     
    deallocate(dist,ndp) 

end subroutine krig_drift                                                           
!----------------------------------------------------------------------
subroutine calc_drift 
    use gb 
	implicit none

	integer :: k, num

    if(ndata.lt.3) then 
        call range_error(  & 
        'Number of field data points must be ',  & 
        'greater than or equal to 3',' ') 
        return 
    endif 

    call krig_dparams 
    if(abort) return 
    num=ndata 

    !     Krig value for field data
    call mess_laf 
    call IWinOpen(999,1,18,1) 
!    write(99,*) ' calc_drift' 
    do  k=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
!        write(99,*) k,xd(k),yd(k),zd(k) 
        call krig_drift(xd(k),yd(k),zd(k),d_drift(k),d_residual(k)) 
        num=num-1 
        call IWinOutStringXY(2,1,'POINTS LEFT:') 
        call IWinOutIntegerXY(14,1,num,5) 
    end do 
    call IWinClose(1) 

end subroutine calc_drift                                                           
!----------------------------------------------------------------------
subroutine plot_semivariogram 
    use gb 
	implicit none

	integer :: i

    call IGrAreaClear 
    call IGrColourN(white) 
    do  i=1,3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        if(do_title(i)) then 
            call plot_title(i) 
        endif 
    end do 
    call plot_xax 
    call plot_yax 
    do  i=1,nsvbin                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        if(nzbin(i).gt.0) then 
            call IGrMarker(davg(i),zavg(i),4) 
        endif 
    end do 

    call plot_svgm_func 

end subroutine plot_semivariogram                                                   
!----------------------------------------------------------------------
subroutine plot_svgm_func 
    use gb 
	implicit none

	integer :: i
	real(dr) :: xdd, ydd
	real :: svgm_val, dl, dl_inc
    !
    call IGrColourN(yellow) 
    call IGrMoveTo(0.0,svgm_val(0.0d0,0.0d0)) 
    dl=0. 
    dl_inc=(gxmax-gxmin)/100. 
    do  i=1,100                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
        xdd=sqrt(dl**2/2.) 
        ydd=sqrt(dl**2/2.) 
        call IGrLineTo(dl,svgm_val(xdd,ydd)) 
        dl=dl+dl_inc 
    end do 

end subroutine plot_svgm_func                                                       
!----------------------------------------------------------------------
subroutine calc_semivariogram(func) 
    use gb 
	implicit none

	integer :: i, j, k, ntotbin
	real :: zmean, zdif_max, zdif_min, dlag, zdif, xbin_bot, xbin_top

    real func(ndata) 

    logical found 

    zmean=0. 

    !     Determine bounds of semivariogram plot
    dlag_max=-1.e20 
    zdif_max=-1.e20 
    do  i=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
        zmean=zmean+func(i) 
        do  j=i+1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
            dlag=sqrt((xd(i)-xd(j))**2 + (yd(i)-yd(j))**2) 
            zdif=(func(i)-func(j))**2 
            if(dlag.gt.dlag_max) dlag_max=dlag 
            if(zdif.gt.zdif_max) zdif_max=zdif 
        end do 
    end do 
    !
    zmean=zmean/ndata 
    var=0. 

    dlag_min=0. 
    dlag_inc=(dlag_max-dlag_min)/nsvbin 

    !     Sort data into bins
    do  i=1,nsvbin                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        davg(i)=0. 
        zavg(i)=0. 
        nzbin(i)=0 
    end do 

    do  i=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
        var=var+(func(i)-zmean)**2 
        do  j=i+1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
            dlag=sqrt((xd(i)-xd(j))**2 + (yd(i)-yd(j))**2) 
            zdif=(func(i)-func(j))**2 
            found=.false. 
            xbin_bot=dlag_min 
            do k=1,nsvbin 
				xbin_top=xbin_bot+dlag_inc 
				if(dlag.gt.xbin_bot .and. dlag.le.xbin_top) then 
					nzbin(k)=nzbin(k)+1 
					zavg(k)=zavg(k)+zdif 
					davg(k)=davg(k)+dlag 
					exit 
				endif 
				xbin_bot=xbin_top 
			end do
        end do 
    end do 

    var=var/ndata 

    zdif_max=-1.e20 
    ntotbin=0 
    do  i=1,nsvbin                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        ntotbin=ntotbin+nzbin(i) 
        if(nzbin(i).gt.0) then 
            zavg(i)=zavg(i)/nzbin(i)/2. 
            davg(i)=davg(i)/nzbin(i) 
            if(zavg(i).gt.zdif_max) zdif_max=zavg(i) 
        endif 
    end do 

    zdif_min=0. 

    delz_max=var*2. 
    delz_min=0. 

    call set_svgm_plot 

end subroutine calc_semivariogram                                                   
!----------------------------------------------------------------------
subroutine krig_params 
    use gb 
	implicit none

	integer :: idrift

    external krig_form_chk 
    character*20 str 

	integer :: kexit
	integer, parameter :: alt_exit=26

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,22) 
    call IFormLoad('w',formdir(:frmlen)//'krig.ifd',-1) 

    if(npmax.eq.0) then 
        npmax=min(30,ndata) 
        npmin=min(30,ndata) 
        xsd=xmax-xmin 
        ysd=xsd 
        varplus=lin_sill 
    else 
        npmax=min(npmax,ndata) 
        npmin=min(npmax,ndata) 
    endif 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(501,xsd,frmt(nfrmt_gen)) 
    call IFormPutReal(502,ysd,frmt(nfrmt_gen)) 
    call IntegerToString(ndata,str,'(i7)') 
    call IFormProtection(11,'U') 
    call IFormPutString(11,str) 
    call IFormProtection(11,'P') 
    call IFormPutInteger(504,npmin) 
    call IFormPutInteger(503,npmax) 
    call IFormPutInteger(505,kdrift) 
    call iplt_set(idrift,do_drift) 
    call IFormPutMenu(506,yn,2,idrift) 
    call IFormPutReal(507,varplus,frmt(nfrmt_gen)) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form

	do
		call IFormEditUser(ifinit,ifexit,krig_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('krig.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case (alt_exit)  ! fred  is this ever used
			call IFormPutReal(501,xsd,frmt(nfrmt_gen)) 
			call IFormPutReal(502,ysd,frmt(nfrmt_gen)) 
			call IFormPutInteger(504,npmin) 
			call IFormPutInteger(503,npmax) 
			call IFormPutInteger(505,kdrift) 
			call IFormPutReal(507,varplus,frmt(nfrmt_gen)) 
			call IFormShowField(501) 
			call IFormShowField(502) 
			call IFormShowField(503) 
			call IFormShowField(504) 
			call IFormShowField(505) 
			ifinit = ifexit 
		case default 
			call IWinClose(1) 
			call IFormGetReal(501,xsd) 
			call IFormGetReal(502,ysd) 
			call IFormGetInteger(504,npmin) 
			call IFormGetInteger(503,npmax) 
			call IFormGetInteger(505,kdrift) 
			call IFormGetMenu(506,idrift) 
			call flag_set(idrift,do_drift) 
			call IFormGetReal(507,varplus)
			return 
		end select
	end do

end subroutine krig_params                                                          
!----------------------------------------------------------------------
subroutine krig_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk, npmin_f, npmax_f,  kdrift_f
	real :: xsd_f, ysd_f, varplus_f

    select case (ifield)
	case (501)  
        call IFormGetReal(501,xsd_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutDouble(501,xmax-xmin,frmt(nfrmt_gen)) 
        else if(xsd_f.lt.val_min) then 
            call warn_wait('X search distance too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_min,frmt(nfrmt_gen)) 
        else if(xsd_f.gt.val_max) then 
            call warn_wait('X search distance too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetReal(502,ysd_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutDouble(502,ymax-ymin,frmt(nfrmt_gen)) 
        else if(ysd_f.lt.val_min) then 
            call warn_wait('Y search distance too small...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_min,frmt(nfrmt_gen)) 
        else if(ysd_f.gt.val_max) then 
            call warn_wait('Y search distance too big...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_max,frmt(nfrmt_gen)) 
        endif 
    case (504)  
        call IFormGetInteger(504,npmin_f) 
        call IFormGetInteger(505,kdrift_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=504 
            call IFormPutInteger(504,npmin) 
        else if(kdrift_f.eq.1) then 
            if(npmin_f.lt.3) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,3) 
            endif 
        else if(kdrift_f.eq.2) then 
            if(npmin_f.lt.7) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,7) 
                if(npmax_f.lt.7) call IFormPutInteger(503,7) 
            endif 
        else if(kdrift_f.eq.3) then 
            if(npmin_f.lt.12) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,12) 
                if(npmax_f.lt.12) call IFormPutInteger(503,12) 
            endif 
        else if(npmin_f.gt.maxmat-3) then 
            call warn_wait('Minimum points too big...will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutInteger(504,maxmat-3) 
        else if(npmin_f.gt.ndata) then 
            call warn_wait('Minimum points too big...will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutInteger(504,ndata) 
        endif 
    case (503)  
        call IFormGetInteger(503,npmax_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutInteger(503,npmax) 
        else if(npmax_f.lt.3) then 
            call warn_wait('Maximum points too small...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutInteger(503,3) 
        else if(npmax_f.gt.maxmat-3) then 
            call warn_wait('Maximum points too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutInteger(503,maxmat-3) 
        else if(npmax_f.gt.ndata) then 
            call warn_wait('Maximum points too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutInteger(503,ndata) 
        endif 
    case (505)  
        call IFormGetInteger(504,npmin_f) 
        call IFormGetInteger(505,kdrift_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,kdrift) 
        else if(kdrift_f.lt.0) then 
            call warn_wait('Degree of drift too small...will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,0) 
        else if(kdrift_f.gt.3) then 
            call warn_wait('Degree of drift too big...will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,3) 
        else if(kdrift_f.eq.1) then 
            if(npmin_f.lt.4) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,4) 
            endif 
        else if(kdrift_f.eq.2) then 
            if(ndata.lt.7) then 
                call warn_wait  & 
                ('Need at least 7 data points for 2nd-degree drift') 
                iexitk=0 
                ifield=505 
                call IFormPutInteger(505,1) 
            else 
                if(npmin_f.lt.7) then 
                    call warn_wait('Minimum points too small...will reset') 
                    iexitk=0 
                    ifield=504 
                    call IFormPutInteger(504,7) 
                endif 
            endif 
        else if(kdrift_f.eq.3) then 
            if(ndata.lt.12) then 
                call warn_wait  & 
                ('Need at least 12 data points for 3rd-degree drift') 
                iexitk=0 
                ifield=505 
                call IFormPutInteger(505,1) 
            else 
                if(npmin_f.lt.12) then 
                    call warn_wait('Minimum points too small...will reset') 
                    iexitk=0 
                    ifield=504 
                    call IFormPutInteger(504,12) 
                endif 
            endif 
        endif 
    case (507)  
        call IFormGetReal(507,varplus_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=507 
            call IFormPutDouble(507,ymax-ymin,frmt(nfrmt_gen)) 
        else if(varplus_f.lt.val_min) then 
            call warn_wait('Variance too small...will reset') 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,val_min,frmt(nfrmt_gen)) 
        else if(varplus_f.gt.val_max) then 
            call warn_wait('Variance too big...will reset') 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,val_max,frmt(nfrmt_gen)) 
        endif 
    end select 

    call IFormGetInteger(504,npmin_f) 
    npmin_f=max(npmin_f,3) ! npmin_f is at least 3
    npmin_f=min(npmin_f,ndata) ! npmin_f is at most ndata
    call IFormPutInteger(504,npmin_f) 
    call IFormShowField(504) 
     
    call IFormGetInteger(503,npmax_f) 
    npmax_f=min(npmax_f,ndata) ! npmax_f is at most ndata
    npmax_f=max(npmax_f,npmin_f) ! npmax_f is at least npmin_f
    call IFormPutInteger(503,npmax_f) 
    call IFormShowField(503) 

end subroutine krig_form_chk                                                        
!----------------------------------------------------------------------
subroutine move_gau_nugget 
    use gb 
	implicit none

	real :: gxrel, gyrel
	real :: o_gau_nugget
	real :: xm, ym, xm2, ym2, ydiff

    o_gau_nugget=gau_nugget 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),gyrel(.5)) 
    xm=gxrel(.5) 
    ym=gyrel(.5) 
    ydiff=0.0 


	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			gau_nugget=o_gau_nugget+ydiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case (left_mouse_down)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		case (right_mouse_down)  
			gau_nugget=o_gau_nugget 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		end select

	end do

    call ed_gau_svgm 

end subroutine move_gau_nugget                                                      
!----------------------------------------------------------------------
subroutine move_gau_sill 
    use gb 
	implicit none

	real :: gxrel, gyrel
	real :: o_gau_sill
	real :: xm, ym, xm2, ym2, ydiff

    o_gau_sill=gau_sill 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),min(gau_sill,gyrel(.5))) 
    xm=gxrel(.5) 
    ym=min(gau_sill,gyrel(.5)) 
    ydiff=0.0 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			ydiff=ym2-ym 
			gau_sill=o_gau_sill+ydiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 

		case (left_mouse_down) 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		case (right_mouse_down) 
			gau_sill=o_gau_sill 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm,ym+ydiff) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		end select
	
	end do
		 
    call ed_gau_svgm 

end subroutine move_gau_sill                                                        
!----------------------------------------------------------------------
subroutine move_gau_range 
    use gb 
	implicit none

	real :: gxrel, gyrel
	real :: o_gau_range
	real :: xm, ym, xm2, ym2, xdiff

    o_gau_range=gau_range 
    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(min(gau_range,gxrel(1.)),gyrel(.5)) 
    xm=min(gau_range,gxrel(1.)) 
    ym=gyrel(.5) 
    xdiff=0.0 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 
			xm2=max(InfoGraphics(5),gxrel(.00001)) 
			ym2=InfoGraphics(6) 
			xdiff=xm2-xm 
			gau_range=xm+xdiff 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 

		case (left_mouse_down)  
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		case (right_mouse_down)  
			gau_range=o_gau_range 
			call IMouseCursorHide 
			call IGrMoveTo(xm,ym) 
			call IGrLineTo(xm+xdiff,ym) 
			call IGrPoint(xm,ym) 
			call plot_svgm_func 
			call IGrPlotMode('N') 
			exit

		end select

	end do

    call ed_gau_svgm 

end subroutine move_gau_range                                                       
!----------------------------------------------------------------------
subroutine ed_gau_svgm 
    use gb 
	implicit none

	real :: gxrel, gyrel

    external gau_svgm_form_chk 
	integer :: kexit
	integer, parameter :: mv_rng=36
	integer, parameter :: mv_nug=37
	integer, parameter :: mv_sil=38

    abort=.false. 
    svgm_type=4 
    if(gau_sill.lt.1.e-20) then 
        gau_range=gxrel(.5) 
        gau_nugget=0.0 
        gau_sill=gyrel(.5) 
    endif 
    call do_screen_plot 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,12) 
    call IFormLoad('w',formdir(:frmlen)//'gau_svgm.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(501,gau_range,frmt(nfrmt_gen)) 
    call IFormPutReal(502,gau_nugget,frmt(nfrmt_gen)) 
    call IFormPutReal(503,gau_sill,frmt(nfrmt_gen)) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,gau_svgm_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('gau_svgm.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case (mv_rng)
			call IWinClose(1) 
			call IFormGetReal(501,gau_range) 
			call IFormGetReal(502,gau_nugget) 
			call IFormGetReal(503,gau_sill) 
			call move_gau_range 
			exit
		case (mv_nug)
			call IWinClose(1) 
			call IFormGetReal(501,gau_range) 
			call IFormGetReal(502,gau_nugget) 
			call IFormGetReal(503,gau_sill) 
			call move_gau_nugget 
			exit
		case (mv_sil)
			call IWinClose(1) 
			call IFormGetReal(501,gau_range) 
			call IFormGetReal(502,gau_nugget) 
			call IFormGetReal(503,gau_sill) 
			call move_gau_sill 
			exit
		case default 
			call IWinClose(1) 
			call IFormGetReal(501,gau_range) 
			call IFormGetReal(502,gau_nugget) 
			call IFormGetReal(503,gau_sill) 
			varplus=gau_sill 
			exit
		end select
	end do

end subroutine ed_gau_svgm                                                          
!----------------------------------------------------------------------
subroutine gau_svgm_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk

    real gau_range_f,gau_nugget_f,gau_sill_f 

    select case (ifield)
	case (501)  
        call IFormGetReal(501,gau_range_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.,frmt(nfrmt_gen)) 
        else if(gau_range_f.lt.0.) then 
            call warn_wait('Slope less than zero...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.,frmt(nfrmt_gen)) 
        else if(gau_range_f.gt.val_max) then 
            call warn_wait('Slope too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetReal(502,gau_nugget_f) 
        call IFormGetReal(503,gau_sill_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(gau_nugget_f.lt.0.) then 
            call warn_wait('Nugget less than zero...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,0.,frmt(nfrmt_gen)) 
        else if(gau_nugget_f.gt.gau_sill_f) then 
            call warn_wait('Nugget > sill...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,gau_sill_f,frmt(nfrmt_gen)) 
        endif 
    case (503) 
        call IFormGetReal(502,gau_nugget_f) 
        call IFormGetReal(503,gau_sill_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        else if(gau_sill_f.lt.gau_nugget_f) then 
            call warn_wait('Sill < nugget...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,gau_nugget_f,frmt(nfrmt_gen)) 
        else if(gau_sill_f.gt.val_max) then 
            call warn_wait('Sill too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine gau_svgm_form_chk                                                    
!----------------------------------------------------------------------
subroutine krig_point(x1,y1,prop,seoe,drft,resid) 
    use gb 
	implicit none

	integer :: i, j, npfound, ierr
	real(dr) :: xdd, ydd
	real :: svgm_val, seoe, drft, resid, prop


    real coeff_m(maxmat,maxmat),fv(maxmat),fd(maxmat),c(maxmat) 
    integer nequn 
    real(dr) x1,y1 

    real,    ALLOCATABLE :: dist(:)	! local work array
    integer, ALLOCATABLE :: ndp(:)		! local work array
     
    allocate(dist(ndata),ndp(ndata),stat=ialloc) 
    call check_alloc(ialloc,'Krige work arrays') 
     
    !     Pick closest field points for kriging.
    npfound=0 
    do  i=1,ndata                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        dist(i)=sqrt(((xd(i)-x1)*ysd/xsd)**2+((yd(i)-y1))**2) 
        if(dist(i).le.ysd) then 
            npfound=npfound+1 
        endif 
    end do 

    if(npfound.gt.npmax) then 
        npfound=npmax 
    else if(npfound.lt.npmin) then 
        npfound=npmin 
    endif 
    if(npfound.lt.ndata) then 
        call indexx3(ndata,dist,ndp) 
    else 
        do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
            ndp(i)=i 
        end do 
    endif 

!     Form the coefficient matrix (left hand side)
    do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        do  j=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
            xdd=xd(ndp(i))-xd(ndp(j)) 
            ydd=yd(ndp(i))-yd(ndp(j)) 
            coeff_m(i,j)=svgm_val(xdd,ydd) 
        end do 
    end do 

    do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        coeff_m(i,npfound+1)=1.0 
        coeff_m(npfound+1,i)=1.0 
        if(kdrift.gt.0) then 
            coeff_m(i,npfound+2)=xd(ndp(i))-x1 
            coeff_m(i,npfound+3)=yd(ndp(i))-y1 
            coeff_m(npfound+2,i)=xd(ndp(i))-x1 
            coeff_m(npfound+3,i)=yd(ndp(i))-y1 
        endif 
        if(kdrift.gt.1) then 
            coeff_m(i,npfound+4)=(xd(ndp(i))-x1)**2 
            coeff_m(i,npfound+5)=(yd(ndp(i))-y1)**2 
            coeff_m(i,npfound+6)=(yd(ndp(i))-y1)*(xd(ndp(i))-x1) 
            coeff_m(npfound+4,i)=(xd(ndp(i))-x1)**2 
            coeff_m(npfound+5,i)=(yd(ndp(i))-y1)**2 
            coeff_m(npfound+6,i)=(yd(ndp(i))-y1)*(xd(ndp(i))-x1) 
        endif 
        if(kdrift.gt.2) then 
            coeff_m(i,npfound+7)=(xd(ndp(i))-x1)**3 
            coeff_m(i,npfound+8)=(yd(ndp(i))-y1)**3 
            coeff_m(i,npfound+9)=(yd(ndp(i))-y1)*((xd(ndp(i))-x1)**2) 
            coeff_m(i,npfound+10)=((yd(ndp(i))-y1)**2)*(xd(ndp(i))-x1) 
            coeff_m(npfound+7,i)=(xd(ndp(i))-x1)**3 
            coeff_m(npfound+8,i)=(yd(ndp(i))-y1)**3 
            coeff_m(npfound+9,i)=(yd(ndp(i))-y1)*((xd(ndp(i))-x1)**2) 
            coeff_m(npfound+10,i)=((yd(ndp(i))-y1)**2)*(xd(ndp(i))-x1) 
        endif 
    end do 
    do  i=npfound+1,npfound+3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         
        do  j=npfound+1,npfound+3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         
            coeff_m(i,j)=0.0 
        end do 
    end do 

    !     Form the right hand side
    do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
        xdd=xd(ndp(i))-x1 
        ydd=yd(ndp(i))-y1 
        fv(i)=svgm_val(xdd,ydd) 
    end do 
    fv(npfound+1)=1.0 
    fv(npfound+2)=0.0 
    fv(npfound+3)=0.0 
    fv(npfound+4)=0.0 
    fv(npfound+5)=0.0 
    fv(npfound+6)=0.0 
    fv(npfound+7)=0.0 
    fv(npfound+8)=0.0 
    fv(npfound+9)=0.0 
    fv(npfound+10)=0.0 

    !    set the number of equations to solve
    nequn = 1 
    if(kdrift.eq.1) then 
        nequn = 3 
    else if(kdrift.eq.2) then 
        nequn = 6 
    else if(kdrift.eq.3) then 
        nequn = 10 
    endif 

    do  i=1,npfound+nequn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            
        c(i) = fv(i) 
    end do 

    !     compute the value at this point
    call gaussj(coeff_m,npfound+nequn,maxmat,fv,ierr) 
    if(ierr.ne.0) then 
        do i=1,npfound 
            write(99,*) ndp(i),xd(ndp(i)),yd(ndp(i)),fv(i) 
        end do 
    end if 
    prop=0.0 
    do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
        prop=prop+fv(i)*zd(ndp(i)) 
    end do 

    !     Compute the standard error of the estimate ********
    seoe = 0.0 
    do  i=1,npfound+nequn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            
        seoe=seoe+fv(i)*c(i) 
    end do 
    if(seoe.ge.0.0) then 
        seoe=sqrt(seoe) 
    else 
        seoe=0.0 
    endif 

    if(do_drift) then 
        !       Re-form the coefficient matrix (left hand side)
        do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
            do  j=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
                xdd=xd(ndp(i))-xd(ndp(j)) 
                ydd=yd(ndp(i))-yd(ndp(j)) 
                coeff_m(i,j)=svgm_val(xdd,ydd) 
            end do 
        end do 
        !
        do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
            coeff_m(i,npfound+1)=1.0 
            coeff_m(npfound+1,i)=1.0 
            if(kdrift.gt.0) then 
                coeff_m(i,npfound+2)=xd(ndp(i))-x1 
                coeff_m(i,npfound+3)=yd(ndp(i))-y1 
                coeff_m(npfound+2,i)=xd(ndp(i))-x1 
                coeff_m(npfound+3,i)=yd(ndp(i))-y1 
            endif 
            if(kdrift.gt.1) then 
                coeff_m(i,npfound+4)=(xd(ndp(i))-x1)**2 
                coeff_m(i,npfound+5)=(yd(ndp(i))-y1)**2 
                coeff_m(i,npfound+6)=(yd(ndp(i))-y1)*(xd(ndp(i))-x1) 
                coeff_m(npfound+4,i)=(xd(ndp(i))-x1)**2 
                coeff_m(npfound+5,i)=(yd(ndp(i))-y1)**2 
                coeff_m(npfound+6,i)=(yd(ndp(i))-y1)*(xd(ndp(i))-x1) 
            endif 
            if(kdrift.gt.2) then 
                coeff_m(i,npfound+7)=(xd(ndp(i))-x1)**3 
                coeff_m(i,npfound+8)=(yd(ndp(i))-y1)**3 
                coeff_m(i,npfound+9)=(yd(ndp(i))-y1)*((xd(ndp(i))-x1)**2) 
                coeff_m(i,npfound+10)=((yd(ndp(i))-y1)**2)*(xd(ndp(i))-x1) 
                coeff_m(npfound+7,i)=(xd(ndp(i))-x1)**3 
                coeff_m(npfound+8,i)=(yd(ndp(i))-y1)**3 
                coeff_m(npfound+9,i)=(yd(ndp(i))-y1)*((xd(ndp(i))-x1)**2) 
                coeff_m(npfound+10,i)=((yd(ndp(i))-y1)**2)*(xd(ndp(i))-x1) 
            endif 
        end do 
        do  i=npfound+1,npfound+3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
            do  j=npfound+1,npfound+3                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
                coeff_m(i,j)=0.0 
            end do 
        end do 

        !       Form the right hand side
        do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
            fd(i)=varplus 
        end do 
        fd(npfound+1)=1.0 
        fd(npfound+2)=0.0 
        fd(npfound+3)=0.0 
        fd(npfound+4)=0.0 
        fd(npfound+5)=0.0 
        fd(npfound+6)=0.0 
        fd(npfound+7)=0.0 
        fd(npfound+8)=0.0 
        fd(npfound+9)=0.0 
        fd(npfound+10)=0.0 
        !
        call gaussj(coeff_m,npfound+nequn,maxmat,fd,ierr) 
        drft=0.0 
        do  i=1,npfound                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
            drft=drft+fd(i)*zd(ndp(i)) 
        end do 
        resid=prop-drft 
         
    endif 
     
    deallocate(dist,ndp) 

end subroutine krig_point                                                           
!----------------------------------------------------------------------
subroutine krig_dparams 
    use gb 
	implicit none

	integer :: idrift

    external krig_d_form_chk 
    character*20 str 

	integer :: kexit
	integer, parameter :: alt_exit=26

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,17) 
    call IFormLoad('w',formdir(:frmlen)//'krig_d.ifd',-1) 
    !
    if(npmax.eq.0) then 
        npmax=min(8,ndata) 
        npmin=min(8,ndata) 
        xsd=xmax-xmin 
        ysd=xsd 
    endif 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(501,xsd,frmt(nfrmt_gen)) 
    call IFormPutReal(502,ysd,frmt(nfrmt_gen)) 
    call IntegerToString(ndata,str,'(i7)') 
    call IFormProtection(11,'U') 
    call IFormPutString(11,str) 
    call IFormProtection(11,'P') 
    call IFormPutInteger(504,npmin) 
    call IFormPutInteger(503,npmax) 
    call IFormPutInteger(505,kdrift) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form

	do
		call IFormEditUser(ifinit,ifexit,krig_d_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('krig_d.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case (alt_exit)  ! fred  is this ever used
			call IFormPutReal(501,xsd,frmt(nfrmt_gen)) 
			call IFormPutReal(502,ysd,frmt(nfrmt_gen)) 
			call IFormPutInteger(504,npmin) 
			call IFormPutInteger(503,npmax) 
			call IFormPutInteger(505,kdrift) 
			call IFormShowField(501) 
			call IFormShowField(502) 
			call IFormShowField(503) 
			call IFormShowField(504) 
			call IFormShowField(505) 
			ifinit = ifexit 
		case default
			call IWinClose(1) 
			call IFormGetReal(501,xsd) 
			call IFormGetReal(502,ysd) 
			call IFormGetInteger(504,npmin) 
			call IFormGetInteger(503,npmax) 
			call IFormGetInteger(505,kdrift) 
			call IFormGetMenu(506,idrift) 
			call flag_set(idrift,do_drift)
			return 
		end select
	end do

end subroutine krig_dparams                                                         
!----------------------------------------------------------------------
subroutine krig_d_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk, npmax_f, npmin_f, kdrift_f
	real :: xsd_f, ysd_f

    select case (ifield)
	case (501)  
        call IFormGetReal(501,xsd_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutDouble(501,xmax-xmin,frmt(nfrmt_gen)) 
        else if(xsd_f.lt.val_min) then 
            call warn_wait('X search distance too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_min,frmt(nfrmt_gen)) 
        else if(xsd_f.gt.val_max) then 
            call warn_wait('X search distance too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502)  
        call IFormGetReal(502,ysd_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutDouble(502,ymax-ymin,frmt(nfrmt_gen)) 
        else if(ysd_f.lt.val_min) then 
            call warn_wait('Y search distance too small...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_min,frmt(nfrmt_gen)) 
        else if(ysd_f.gt.val_max) then 
            call warn_wait('Y search distance too big...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_max,frmt(nfrmt_gen)) 
        endif 
    case (503) 
        call IFormGetInteger(503,npmax_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutInteger(503,npmax) 
        else if(npmax_f.lt.3) then 
            call warn_wait('Maximum points too small...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutInteger(503,3) 
        else if(npmax_f.gt.maxmat-3) then 
            call warn_wait('Maximum points too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutInteger(503,maxmat-3) 
        endif 
    case (504)  
        call IFormGetInteger(504,npmin_f) 
        call IFormGetInteger(505,kdrift_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=504 
            call IFormPutInteger(504,npmin) 
        else if(kdrift_f.eq.1) then 
            if(npmin_f.lt.4) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,4) 
            endif 
        else if(kdrift_f.eq.2) then 
            if(npmin_f.lt.7) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,7) 
            endif 
        else if(kdrift_f.eq.3) then 
            if(npmin_f.lt.12) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,12) 
            endif 
        else if(npmin_f.gt.maxmat-3) then 
            call warn_wait('Minimum points too big...will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutInteger(504,maxmat-3) 
        endif 
    case (505)  
        call IFormGetInteger(504,npmin_f) 
        call IFormGetInteger(505,kdrift_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,kdrift) 
        else if(kdrift_f.lt.0) then 
            call warn_wait('Degree of drift too small...will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,1) 
        else if(kdrift_f.gt.3) then 
            call warn_wait('Degree of drift too big...will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,3) 
        else if(kdrift_f.eq.1) then 
            if(npmin_f.lt.4) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,4) 
            endif 
        else if(kdrift_f.eq.2) then 
            if(npmin_f.lt.7) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,7) 
            endif 
        else if(kdrift_f.eq.3) then 
            if(npmin_f.lt.12) then 
                call warn_wait('Minimum points too small...will reset') 
                iexitk=0 
                ifield=504 
                call IFormPutInteger(504,12) 
            endif 
        endif 
    end select 

    if(ifield.ne.504) then 
        call IFormGetInteger(503,npmax_f) 
        call IFormGetInteger(504,npmin_f) 
        if(npmax_f.lt.npmin_f) then 
            call IFormShowField(504) 
            call warn_wait('Maximum points < Minimum points') 
            iexitk=0 
            ifield=504 
            return 
        endif 
    endif 

end subroutine krig_d_form_chk                                                      
