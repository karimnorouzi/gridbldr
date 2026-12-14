 
!----------------------------------------------------------------------
subroutine mouse_show_read(xm,ym,right,mhelp) 
    use gb 
	implicit none

    character*(*) mhelp 
    character*20 label1,label2 
    logical right 
    real(dr) xm,ym 
     
    call IWinOpen(nwx,nwy,20,2) 
    call IGrPlotMode('e') 
    call IGrCharJustify('c') 
    call IGrCharSize(1.5,0.8) 
    call IGrColourN(white) 
    right=.false. 
    xm=InfoGraphics(5) 
    ym=InfoGraphics(6) 
    write(label1,frmt(nfrmt_gen)) xm 
    write(label2,frmt(nfrmt_gen)) ym 
    call IWinOutStringXY(1,1,label1) 
    call IWinOutStringXY(1,2,label2) 
    call IMouseCursorXYG(sngl(xm),sngl(ym)) 
    call IMouseCursorShow 

    do 
		CALL InKeyEvent(KEY) 
		select case (key)
		case (f1_key) 
			call do_help(mhelp) 
	
		case (mouse_move)
			xm=InfoGraphics(5) 
			ym=InfoGraphics(6) 
			call IMouseCursorShow 
			xm=xm-mod(sngl(xm),accx) 
			ym=ym-mod(sngl(ym),accy) 
			write(label1,frmt(nfrmt_gen)) xm 
			write(label2,frmt(nfrmt_gen)) ym 
			call IWinOutStringXY(1,1,label1) 
			call IWinOutStringXY(1,2,label2) 
		
		case (left_mouse_down)
			exit
			
		case (right_mouse_down) 		
			right=.true. 
			exit

		end select

	end do


    call IWinClose(1) 
    call IGrPlotMode('n') 

end subroutine mouse_show_read                                                      
!----------------------------------------------------------------------
subroutine mouse_read(xm,ym,right,mhelp) 
    use gb 
	implicit none

    character*(*) mhelp 
    logical :: right 
    real(dr) xm,ym 

    call IGrPlotMode('e') 
    right=.false. 
    xm=InfoGraphics(5) 
    ym=InfoGraphics(6) 
    call IMouseCursorXYG(sngl(xm),sngl(ym)) 
    call IMouseCursorShow 

    do 
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key) 
			call do_help(mhelp) 

		case (mouse_move)
			xm=InfoGraphics(5) 
			ym=InfoGraphics(6) 
			call IMouseCursorShow 

		case (left_mouse_down) 
			exit

		case(right_mouse_down) 
			right=.true.
			exit
		
		end select	 

	end do

    call IWinClose(1) 
    call IGrPlotMode('n') 

end subroutine mouse_read                                                           
!----------------------------------------------------------------------
subroutine mouse_pre 
    use gb 
	implicit none

	integer :: iaccold, ixacc, iyacc, kexit

    character(7) :: acc(10) 
    data acc/  & 
    '10000.0',  & 
    '1000.0',  & 
    '100.0',  & 
    '10.0',  & 
    '1.0',  & 
    '0.1',  & 
    '0.01',  & 
    '0.001',  & 
    '0.0001',  & 
    '0.00001'/ 

    iaccold=5-nint(log10(accx)) 
	do
		call menu_laf 
		ixacc=IMenuCycle(acc,10,itoolx,itooly,'Precision x: ',1,iaccold) 
		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('mouse.edt') 
		case default
			exit
		end select 
	end do
    accx=10.**(4-(ixacc-1)) 

    iaccold=5-nint(log10(accy)) 
	do
		call menu_laf 
		iyacc=IMenuCycle(acc,10,itoolx,itooly,'Precision y: ',1,iaccold) 
		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('mouse.edt') 
		case default
			exit
		end select 
	end do
    accy=10.**(4-(iyacc-1)) 

end subroutine mouse_pre                                                            
!----------------------------------------------------------------------
subroutine move_titles 
    use gb 
	implicit none

	integer :: ncol_old

    logical :: right 
    real(dr) xm,ym,xm2,ym2 
    !
    do
		call IGrCharSize(.4,.4) 
		xm=xtit(1) 
		ym=ytit(1) 
		call IMouseCursorXYG(xtit(1),ytit(1)) 
		
		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if (right) return
        
		call IGrPlotMode('N') 
        ncol_old=ncol_tit 
        ncol_tit=black 
        if(do_title(1)) call plot_title(1) 
        if(do_title(2)) call plot_title(2) 
        if(do_title(3)) call plot_title(3) 
        xtit(2)=xtit(2)+(xm2-xm) 
        ytit(2)=ytit(2)+(ym2-ym) 
        xtit(3)=xtit(3)+(xm2-xm) 
        ytit(3)=ytit(3)+(ym2-ym) 
        xtit(1)=xm2 
        ytit(1)=ym2 
        ncol_tit=ncol_old 
        if(do_title(1)) call plot_title(1) 
        if(do_title(2)) call plot_title(2) 
        if(do_title(3)) call plot_title(3) 
        saved=.false. 

	end do

end subroutine move_titles                                                          
!----------------------------------------------------------------------
subroutine move_title(n) 
    use gb 
	implicit none

	integer :: n, ncol_old

    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xtit(n) 
		ym=ytit(n) 
		call IMouseCursorXYG(xtit(n),ytit(n)) 
		
		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if (right) return
        
		call IGrPlotMode('N') 
        ncol_old=ncol_tit 
        ncol_tit=black 
        if(do_title(n)) call plot_title(n) 
        xtit(n)=xm2 
        ytit(n)=ym2 
        ncol_tit=ncol_old 
        if(do_title(n)) call plot_title(n) 
        saved=.false. 

	end do

end subroutine move_title                                                           
!----------------------------------------------------------------------
subroutine move_company 
    use gb 
	implicit none

	integer :: ncol_old

    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xcomp 
		ym=ycomp 
		call IMouseCursorXYG(xcomp,ycomp) 
		
		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if (right) return
        
		call IGrPlotMode('N') 
        ncol_old=ncol_comp 
        ncol_comp=black 
        call plot_company_name 
        xcomp=xm2 
        ycomp=ym2 
        ncol_comp=ncol_old 
        call plot_company_name 
        saved=.false. 

	end do

end subroutine move_company                                                         
!----------------------------------------------------------------------
subroutine move_date 
    use gb 
	implicit none

	integer :: ncol_old

    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xdate 
		ym=ydate 
		call IMouseCursorXYG(xdate,ydate) 
		
		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if (right) return
        
		call IGrPlotMode('N') 
        ncol_old=ncol_date 
        ncol_date=black 
        call plot_date 
        xdate=xm2 
        ydate=ym2 
        ncol_date=ncol_old 
        call plot_date 
        saved=.false. 

	end do

end subroutine move_date                                                            
!----------------------------------------------------------------------
subroutine move_prop_name(prop_name) 
    use gb 
	implicit none

	integer :: ncol_old
    character*(*) :: prop_name 
     
    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xprop 
		ym=yprop 
		call IMouseCursorXYG(xprop,yprop) 
		
		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if(right) exit
        
		call IGrPlotMode('N') 
        ncol_old=ncol_pname 
        ncol_pname=black 
        call plot_prop_name(prop_name) 
        xprop=xm2 
        yprop=ym2 
        ncol_pname=ncol_old 
        call plot_prop_name(prop_name) 
        saved=.false. 
    end do

end subroutine move_prop_name                                                       
!----------------------------------------------------------------------
subroutine move_vec_name 
    use gb 
	implicit none

	integer :: ncol_old, ncol_old_vecn

    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xvec 
		ym=yvec 
		call IMouseCursorXYG(xvec,yvec) 

		call rubber_line(xm,ym,xm2,ym2,right,'nmove.mse') 
		if (right) return 

        call IGrPlotMode('N') 
        ncol_old=ncol_vec 
        ncol_old_vecn=ncol_vecn	 
        ncol_vec=black 
        ncol_vecn=black 
        call plot_vec_name(vsc_e,asc_e) 
        xvec=xm2 
        yvec=ym2 
        ncol_vec=ncol_old 
        ncol_vecn=ncol_old_vecn 
        call plot_vec_name(vsc_e,asc_e) 
        saved=.false. 

	end do

end subroutine move_vec_name                                                        
!----------------------------------------------------------------------
subroutine move_net_names 
    use gb 
	implicit none

	integer :: ncol_old1, ncol_old2
	real :: o_xfirst, o_yfirst, xdum, ydum

    o_xfirst=xfirst 
    o_yfirst=yfirst 
    call IGrPlotMode('E') 
    call IGrCharJustify('L') 
    call IGrCharSize(cx*flo_sz,cy*flo_sz) 
    call IMouseCursorXYG(xfirst,yfirst) 
    call IMouseCursorHide 
    call plot_first_name 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move)  
			call IMouseCursorHide 
			call plot_first_name 
			xfirst=InfoGraphics(5) 
			yfirst=InfoGraphics(6) 
			call plot_first_name 

		case (left_mouse_down)
			call IMouseCursorHide 
			call plot_first_name 
			call IGrPlotMode('N') 
			xdum=xfirst 
			ydum=yfirst 
			xfirst=o_xfirst 
			yfirst=o_yfirst 
			ncol_old1=ncol_net1 
			ncol_net1=black 
			call plot_first_name 
			ncol_old2=ncol_net2 
			ncol_net2=black 
			call plot_second_name 
			xfirst=xdum 
			yfirst=ydum 
			xsecond=xsecond+(xfirst-o_xfirst) 
			ysecond=ysecond+(yfirst-o_yfirst) 
			ncol_net1=ncol_old1 
			call plot_first_name 
			ncol_net2=ncol_old2 
			call plot_second_name 
			saved=.false. 
			exit

		case (right_mouse_down)
			call IMouseCursorHide 
			call plot_first_name 
			xfirst=o_xfirst 
			yfirst=o_yfirst 
			call IGrPlotMode('N') 
			exit

		end select

	end do

end subroutine move_net_names                                                       
!----------------------------------------------------------------------
subroutine move_first_name 
    use gb 
	implicit none

	integer :: ncol_old
	real :: o_xfirst, o_yfirst, xdum, ydum

    o_xfirst=xfirst 
    o_yfirst=yfirst 
    call IGrPlotMode('E') 
    call IGrCharJustify('L') 
    call IGrCharSize(cx*flo_sz,cy*flo_sz) 
    call IMouseCursorXYG(xfirst,yfirst) 
    call IMouseCursorHide 
    call plot_first_name 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move)  
			call IMouseCursorHide 
			call plot_first_name 
			xfirst=InfoGraphics(5) 
			yfirst=InfoGraphics(6) 
			call plot_first_name 

		case (left_mouse_down) 
			call IMouseCursorHide 
			call plot_first_name 
			call IGrPlotMode('N') 
			xdum=xfirst 
			ydum=yfirst 
			xfirst=o_xfirst 
			yfirst=o_yfirst 
			ncol_old=ncol_net1 
			ncol_net1=black 
			call plot_first_name 
			xfirst=xdum 
			yfirst=ydum 
			ncol_net1=ncol_old 
			call plot_first_name 
			saved=.false. 
			exit

		case (right_mouse_down) 
			call IMouseCursorHide 
			call plot_first_name 
			xfirst=o_xfirst 
			yfirst=o_yfirst 
			call IGrPlotMode('N') 
			exit

		end select 

	end do

end subroutine move_first_name                                                      
!----------------------------------------------------------------------
subroutine move_second_name 
    use gb 
	implicit none

	integer :: ncol_old
	real :: o_xsecond, o_ysecond, xdum, ydum

    o_xsecond=xsecond 
    o_ysecond=ysecond 
    call IGrPlotMode('E') 
    call IGrCharJustify('L') 
    call IGrCharSize(cx*flo_sz,cy*flo_sz) 
    call IMouseCursorXYG(xsecond,ysecond) 
    call IMouseCursorHide 
    call plot_second_name 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help('mvobj.mse') 

		case (mouse_move)  
			call IMouseCursorHide 
			call plot_second_name 
			xsecond=InfoGraphics(5) 
			ysecond=InfoGraphics(6) 
			call plot_second_name 

		case (left_mouse_down) 
			call IMouseCursorHide 
			call plot_second_name 
			call IGrPlotMode('N') 
			xdum=xsecond 
			ydum=ysecond 
			xsecond=o_xsecond 
			ysecond=o_ysecond 
			ncol_old=ncol_net1 
			ncol_net2=black 
			call plot_second_name 
			xsecond=xdum 
			ysecond=ydum 
			ncol_net2=ncol_old 
			call plot_second_name 
			saved=.false.
			exit
			 
		case (right_mouse_down) 
			call IMouseCursorHide 
			call plot_second_name 
			xsecond=o_xsecond 
			ysecond=o_ysecond 
			call IGrPlotMode('N') 
			exit

		end select
	end do	 

end subroutine move_second_name                                                     
!----------------------------------------------------------------------
subroutine move_all 
    use gb 
	implicit none

	real :: xm, ym, xdiff, ydiff, xm2, ym2
	real(dr) :: x1, x2, x3, y1, y2, y3
	real(dr) :: xmr, ymr
	integer :: lm_key, p_el

	real :: gxrel, gyrel

    call ineventselect(0,1+2+8)     ! mouse down, up and move

	do  ! return to move mesh
		
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help('mvobj.mse') 

		case (right_mouse_down)  
			exit 

		case (left_mouse_down) 
			xm=InfoGraphics(5) 
			ym=InfoGraphics(6) 
			xmr=xm
			ymr=ym
			if(have_grid) then
				call find_element(xmr,ymr,p_el)
				if(p_el < 1) cycle 

				x1=x(in(p_el,1))
				x2=x(in(p_el,2))
				x3=x(in(p_el,3))
				y1=y(in(p_el,1))
				y2=y(in(p_el,2))
				y3=y(in(p_el,3))
			else
				x1=xm
				x2=xm
				x3=xm
				y1=ym
				y2=ym
				y3=ym
			endif

			call IGrPlotMode('e') 
			call IGrColourN(yellow) 
			call IGrCharJustify('c') 
			call IGrFillPattern(0,0,0) 

			xm2=xm 
			ym2=ym 
			xdiff=xm2-xm 
			ydiff=ym2-ym 

			do
				CALL InKeyEvent(lm_KEY) 

				select case (lm_key)
				case (mouse_move)  				! rubber line & element
					call IGrMoveTo(xm,ym) 
					call IGrLineTo(xm+xdiff,ym+ydiff) 
					call IGrMoveTo(sngl(x1+xdiff),sngl(y1+ydiff)) 
					call IGrLineTo(sngl(x2+xdiff),sngl(y2+ydiff)) 
					call IGrLineTo(sngl(x3+xdiff),sngl(y3+ydiff)) 
					call IGrLineTo(sngl(x1+xdiff),sngl(y1+ydiff)) 
					call IMouseCursorHide 

					xm2=InfoGraphics(5) 
					ym2=InfoGraphics(6) 
					xdiff=xm2-xm 
					ydiff=ym2-ym 
					call IGrMoveTo(xm,ym) 
					call IGrLineTo(xm+xdiff,ym+ydiff) 
					call IGrMoveTo(sngl(x1+xdiff),sngl(y1+ydiff)) 
					call IGrLineTo(sngl(x2+xdiff),sngl(y2+ydiff)) 
					call IGrLineTo(sngl(x3+xdiff),sngl(y3+ydiff)) 
					call IGrLineTo(sngl(x1+xdiff),sngl(y1+ydiff)) 


				case (left_mouse_up)  
					call IGrMoveTo(xm,ym) 
					call IGrLineTo(xm+xdiff,ym+ydiff) 
					call IGrMoveTo(sngl(x1+xdiff),sngl(y1+ydiff)) 
					call IGrLineTo(sngl(x2+xdiff),sngl(y2+ydiff)) 
					call IGrLineTo(sngl(x3+xdiff),sngl(y3+ydiff)) 
					call IGrLineTo(sngl(x1+xdiff),sngl(y1+ydiff)) 
					call IGrPlotMode('N') 
					gxmin=gxmin-xdiff 
					gxmax=gxmax-xdiff 
					gymin=gymin-ydiff 
					gymax=gymax-ydiff 
					if(zoomed) then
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
					endif
					call screen_scale 
					call do_screen_plot 
					saved=.false. 
					exit
				end select

			end do
   
		end select
	end do

end subroutine move_all                                                             
!----------------------------------------------------------------------
subroutine rubber_box(xm,ym,xm2,ym2,right,mhelp) 
    use gb 
	implicit none

    character*20 label1,label2 
    character*(*) mhelp 
    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    call mouse_show_read(xm,ym,right,mhelp) 
    if(right) then
	    call IWinClose(1) 
		call IGrPlotMode('n') 
		return
	endif
 
    call IWinOpen(nwx,nwy,20,2) 
    call IGrPlotMode('e') 
    call IGrColourN(yellow) 
    call IGrCharJustify('c') 
    call IGrFillPattern(0,0,0) 
    right=.false. 
    xm2=xm 
    ym2=ym 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help(mhelp) 

		case (mouse_move)  
			call IMouseCursorHide 
			call IGrRectangle(sngl(xm),sngl(ym),sngl(xm2),sngl(ym2)) 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			xm2=xm2-mod(sngl(xm2),accx) 
			ym2=ym2-mod(sngl(ym2),accy) 
			write(label1,frmt(nfrmt_gen)) xm2 
			write(label2,frmt(nfrmt_gen)) ym2 
			call IWinOutStringXY(1,1,label1) 
			call IWinOutStringXY(1,2,label2) 
			call IMouseCursorHide 
			call IGrRectangle(sngl(xm),sngl(ym),sngl(xm2),sngl(ym2)) 
		
		case (left_mouse_down) 
			exit

		case (right_mouse_down) 
			right=.true. 
			exit
		
		end select
	end do

    call IMouseCursorHide 
    call IGrRectangle(sngl(xm),sngl(ym),sngl(xm2),sngl(ym2)) 
    call IWinClose(1) 
    call IGrPlotMode('n') 

end subroutine rubber_box                                                           
!----------------------------------------------------------------------
subroutine rubber_circle(xm,ym,xm2,ym2,r,right,mhelp) 
    use gb 
	implicit none

	real :: r

    character*20 label1,label2 
    character*(*) mhelp 
    logical :: right 
    real(dr) xm,ym,xm2,ym2 

    call mouse_show_read(xm,ym,right,mhelp) 
    if(right) then
	    call IWinClose(1) 
		call IGrPlotMode('n') 
		return
	endif
    
	
	call IWinOpen(nwx,nwy,20,2) 
    call IGrPlotMode('e') 
    call IGrColourN(yellow) 
    call IGrCharJustify('c') 
    call IGrFillPattern(0,0,0) 
    right=.false. 
    xm2=xm 
    ym2=ym 
    r=abs(xm-xm2) 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help(mhelp) 

		case (mouse_move)  
			call IMouseCursorHide 
			call IGrCircle(sngl(xm),sngl(ym),r) 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			xm2=xm2-mod(sngl(xm2),accx) 
			ym2=ym2-mod(sngl(ym2),accy) 
			write(label1,frmt(nfrmt_gen)) xm2 
			write(label2,frmt(nfrmt_gen)) ym2 
			call IWinOutStringXY(1,1,label1) 
			call IWinOutStringXY(1,2,label2) 
			r=abs(xm-xm2) 
			call IMouseCursorHide 
			call IGrCircle(sngl(xm),sngl(ym),r) 

		case (left_mouse_down) 
			exit

		case (right_mouse_down) 
			right=.true. 
			exit
		
		end select
	end do
    
	call IMouseCursorHide 
    call IGrCircle(sngl(xm),sngl(ym),r) 
    call IWinClose(1) 
    call IGrPlotMode('n') 

end subroutine rubber_circle                                                        
!----------------------------------------------------------------------
subroutine rubber_line(xm,ym,xm2,ym2,right,mhelp) 
    use gb 
	implicit none

    character*20 label1,label2 
    character*(*) mhelp 
    logical :: right 
    real(dr) xm,ym,xm2,ym2 
    !
    call IGrPlotMode('e') 
    call IGrColourN(yellow) 
    call IGrCharJustify('c') 
    call IGrFillPattern(0,0,0) 
    right=.false. 
    xm2=xm 
    ym2=ym 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help(mhelp) 

		case (mouse_move)  
			call IGrMoveTo(sngl(xm),sngl(ym)) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(xm2),sngl(ym2)) 
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			xm2=xm2-mod(sngl(xm2),accx) 
			ym2=ym2-mod(sngl(ym2),accy) 
			write(label1,frmt(nfrmt_gen)) xm2 
			write(label2,frmt(nfrmt_gen)) ym2 
			call IWinOutStringXY(1,1,label1) 
			call IWinOutStringXY(1,2,label2) 
			call IGrMoveTo(sngl(xm),sngl(ym)) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(xm2),sngl(ym2)) 
		
		case (left_mouse_down) 
			exit

		case (right_mouse_down) 
			right=.true. 
			exit
		
		end select
	end do

    call IGrMoveTo(sngl(xm),sngl(ym)) 
    call IMouseCursorHide 
    call IGrLineTo(sngl(xm2),sngl(ym2)) 
    call IGrPlotMode('n') 

end subroutine rubber_line                                                          
!----------------------------------------------------------------------
subroutine rubber_line_vert(xm,ym,ym2,right,mhelp) 
    use gb 
	implicit none

    character*(*) mhelp 
    logical :: right 
    real(dr) xm,ym,ym2 

    call IGrPlotMode('e') 
    call IGrColourN(yellow) 
    call IGrCharJustify('c') 
    call IGrFillPattern(0,0,0) 
    right=.false. 
    ym2=ym 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help(mhelp) 

		case (mouse_move)  
			call IGrMoveTo(sngl(xm),sngl(ym)) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(xm),sngl(ym2)) 
			ym2=InfoGraphics(6) 
			ym2=ym2-mod(sngl(ym2),accy) 
			call IGrMoveTo(sngl(xm),sngl(ym)) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(xm),sngl(ym2)) 

		case (left_mouse_down) 
			exit

		case (right_mouse_down) 
			right=.true. 
			exit
		
		end select
	end do

    call IGrMoveTo(sngl(xm),sngl(ym)) 
    call IMouseCursorHide 
    call IGrLineTo(sngl(xm),sngl(ym2)) 
    call IGrPlotMode('n') 

end subroutine rubber_line_vert                                                     
!----------------------------------------------------------------------
subroutine rubber_line_horiz(xm,ym,xm2,right,mhelp) 
    use gb 
	implicit none

    character*(*) mhelp 
    logical :: right 
    real(dr) xm,ym,xm2 

    call IGrPlotMode('e') 
    call IGrColourN(yellow) 
    call IGrCharJustify('c') 
    call IGrFillPattern(0,0,0) 
    right=.false. 
    xm2=xm 

	do
		CALL InKeyEvent(KEY) 

		select case (key)
		
		case (f1_key)  
			call do_help(mhelp) 

		case (mouse_move)  
			call IGrMoveTo(sngl(xm),sngl(ym)) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(xm2),sngl(ym)) 
			xm2=InfoGraphics(5) 
			xm2=xm2-mod(sngl(xm2),accx) 
			call IGrMoveTo(sngl(xm),sngl(ym)) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(xm2),sngl(ym)) 

		case (left_mouse_down) 
			exit

		case (right_mouse_down) 
			right=.true. 
			exit
		
		end select
	end do

    call IGrMoveTo(sngl(xm),sngl(ym)) 
    call IMouseCursorHide 
    call IGrLineTo(sngl(xm2),sngl(ym)) 
    call IGrPlotMode('n') 

end subroutine rubber_line_horiz                                                    
!----------------------------------------------------------------------
subroutine size_grid 
    use gb 
	implicit none

	real :: gxrel, gyrel, xm, ym, x_diff, y_diff, xm2, ym2, shrink_x, shrink_y, x_fac, y_fac

    call IGrPlotMode('E') 
    call IGrColourN(yellow) 
    call IGrCharJustify('C') 
    call IGrFillPattern(0,0,0) 
    call IMouseCursorXYG(gxrel(.5),gyrel(.5)) 
    xm=gxrel(.5) 
    ym=gyrel(.5) 
    call IMouseCursorHide 
    call IGrRectangle(sngl(xmin),sngl(ymin),sngl(xmax),sngl(ymax)) 
    x_diff=0.0 
    y_diff=0.0 

	do 
		CALL InKeyEvent(KEY) 
		
		select case (key)
		
		case (f1_key) 
			call do_help('szobj.mse') 
		
		case (mouse_move)  
			call IMouseCursorHide 
			call IGrRectangle(sngl(xmin-x_diff),sngl(ymin-y_diff),  & 
			sngl(xmax+x_diff),sngl(ymax+y_diff)) 
     
			xm2=InfoGraphics(5) 
			ym2=InfoGraphics(6) 
			if (plan_view) then 
				x_diff=((xm2-xm)+(ym2-ym))/2.0 
				y_diff=((xm2-xm)+(ym2-ym))/2.0*(ymax-ymin)/(xmax-xmin) 
			else 
				x_diff=(xm2-xm) 
				y_diff=(ym2-ym) 
			endif 
			call IMouseCursorHide 
			call IGrRectangle(sngl(xmin-x_diff),sngl(ymin-y_diff),  & 
			sngl(xmax+x_diff),sngl(ymax+y_diff)) 

		case (left_mouse_down) 
			call IGrPlotMode('N') 
			shrink_x=abs(100.0+((x_diff*2.0)/(xmax-xmin))*100.0) 
			x_fac=(100.0/shrink_x-1.0)*(gxmax-gxmin)/2.0 
			if (plan_view) then 
				y_fac=(100.0/shrink_x-1.0)*(gymax-gymin)/2.0 
			else 
				shrink_y=abs(100.0+((y_diff*2.0)/(ymax-ymin))*100.0) 
				y_fac=(100.0/shrink_y-1.0)*(gymax-gymin)/2.0 
			endif 
			gxmin=gxmin-x_fac 
			gxmax=gxmax+x_fac 
			gymin=gymin-y_fac 
			gymax=gymax+y_fac 
			call IWinClose(1) 
			call screen_scale 
			call do_screen_plot 
			saved=.false. 
			exit

		case (right_mouse_down) 
			call IMouseCursorHide 
			call IGrRectangle(sngl(xmin-x_diff),sngl(ymin-y_diff),  & 
			sngl(xmax+x_diff),sngl(ymax+y_diff)) 
			call IGrPlotMode('N') 
			exit

		end select

	end do

end subroutine size_grid                                                            
