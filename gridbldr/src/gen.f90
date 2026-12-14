!----------------------------------------------------------------------
subroutine gen_rect_menu 
    use gb 
	implicit none

	integer :: iopt
	character(25) :: option_list(2)
	option_list=(/	'Uniform spacing',  & 
					'Variable spacing'  & 
				/)
			 
	iopt=1
	do
		call vmenu(option_list,2,nwx,nwy,'Rectangular grid','rect.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			do_gendat=.false. 
			call rect_gen 
			if(abort) cycle
			exit
		case (2)
			call rect_variable_gen 
			if(abort) cycle
			exit
		end select
    end do  
end subroutine gen_rect_menu    
                                                   
!----------------------------------------------------------------------
subroutine gen_irr_import_menu 
    use gb
	implicit none
	 
	integer :: inopt, my_IMenuTwo

	integer :: iopt
	character(23) :: option_list(3)
	option_list=(/	'Boundary .GEN',  & 
					'Digitized .DIG',  & 
					'Overlay .OVR'  & 
				/) 

	iopt=1
	do
		call vmenu(option_list,3,nwx,nwy,'Irregular import','irr_imp.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call read_gendat_for_size 
			if(abort) cycle
			call read_gendat 
			plan_view=plan_view_file
			call process_gen_file 
			if(abort) cycle
			call plot_defaults 
			call screen_scale 
			call do_screen_plot 
			call init_chosen 
			call set_bnode_types 
			if(plan_view) then 
				call plan_view_gen2 
			else 
				call cross_gen2 
			endif 
			exit
		case (2)  
			call import_dig_file(.true.) 
			if(abort) cycle
			
			CALL screen_scale 
			call do_screen_plot 
			saved=.false. 
			call init_chosen 
			call set_bnode_types 
			if(plan_view) then 
				call plan_view_gen2 
			else 
				call cross_gen2 
			endif 
			exit
		case (3) 
			call import_ovr_file 
			if(abort) cycle 

			plan_view=plan_view_file
			CALL screen_scale 
			call do_screen_plot 
			saved=.false. 
			call plot_xax 
			call plot_yax 
			inopt=my_IMenuTwo('Read','Define', 'Read or define outer boundary? ',1,1) 
			if(inopt.eq.1) then 
				call read_gendat_for_size 
				if(abort) cycle 
				call read_gendat 
				call process_gen_file 
				if(abort) cycle
				call do_screen_plot 
			else 
				call gen_outer_boundary 
			endif 
			call init_chosen 
			call set_bnode_types 
			if(plan_view) then 
				call plan_view_gen2 
			else 
				call cross_gen2 
			endif 
			exit
		end select
    end do
	 
end subroutine gen_irr_import_menu                                                  
!----------------------------------------------------------------------
subroutine genedit_menu 
    use gb 
   	implicit none

	integer :: inopt, my_IMenuTwo
	integer :: narea, istrt, iend
	
	integer :: iopt
	character(25) :: option_list(15)
	option_list=(/	'Cut',  & 
					'Move node',  & 
					'Parameters',  & 
					'Fix interactive',  & 
					'Fix batch',  & 
					'Refine boundary',  & 
					'Fill boundary', &
					'Disconnect boundary nodes', &
					'Undo',  & 
					'-----------',  & 
					'Do',  & 
					'No grading',  & 
					'Save .GEN',  & 
					'Node info',  & 
					'Area info'  & 
				/)
     
    if(do_grade) option_list(12)='Grading' 
     
    abort=.false. 

    ncut=0 

	iopt=1
	do
		call vmenu(option_list,15,nwx,nwy,'Gen_edit','gen_edit.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			if(nn.gt.1) then 
				if(yesno(' Start over? ',2)) then 
					call IMouseCursorHide 
					call IGrAreaClear 
					!call set_up
					do_gendat=.true.
					abort=.true. 
					nn=0
					area=0
					exit
				else
					iopt=1
					cycle
				endif 
			endif 
		case (1)
			call copy_old 
			call cut_area 
			call set_ob_ab 
			call do_screen_plot 
			ncut=ncut+1 
			call reallocate_cut_arrays(ncut) 
			saved=.false. 
		case (2)  
			call copy_old 
			call move_node 
			call do_screen_plot 
			saved=.false. 
		case (3)  
			call copy_old 
			call gen_params_menu 
		case (4)  
			call copy_old 
			call fix_short_segs 
		case (5)  
			call copy_old 
			do_gendat=.false.
			call p_node_menu 
			do_gendat=.true.
			call get_value('Minimum segment length? ',  & 
			segl_user,frmt(nfrmt_gen)) 
			call fix_short_segs_batch 
			call do_screen_plot 
			saved=.false. 
		case (6)  
			call copy_old 
			do_gendat=.false.
			call p_node_menu 
			do_gendat=.true.
			!     call tog_n_clr
			!     call tog_n_bseg
			!if(abort) cycle 
			call refine_boundary 
			call set_ob_ab 
			call do_screen_plot 
		case (7)  
			call copy_old 
			call gen_uni_bnodes 
			call do_screen_plot 
		case (8)  
			call copy_old 
			do_gendat=.false.
		    call pick_n_bseg(narea,istrt,iend) 
			if(abort) then
				deallocate(lbn)
	        else	
				if(area == 0) then
					call warn_wait('Choose nodes in a subarea, not outer boundary')
				else			
					call disconnect_bnodes(narea,istrt,iend) 
				endif
			endif
			do_gendat=.true.
			call do_screen_plot 
		case (9)  
			call restore_old 
			call do_screen_plot 
		case (11)  
			if(do_grade) then 
				if(ndata.eq.0) then 
					call range_error('Element grading is turned on but',  & 
					'no grade numbers have been defined. ',  & 
					'Returning to gen_edit menu.') 
					cycle 
				else 
					call krig_params 
				endif 
			endif 
			call check_save_gendat 
			exit
		case (12)  
			if(do_grade) then 
				inopt=my_IMenuTwo('Edit','Disable',  & 
				'Edit grading factors or disable grading? ',1,1) 
				if(inopt.eq.1) then 
					call field_menu 
				else 
					do_grade=.false. 
					option_list(12)='No grading' 
				endif 
			else 
				do_grade=.true. 
				option_list(12)='Grading' 
				call field_menu 
			endif 
		case (13)  
			call save_gendat 
		case (14)  
			inopt=my_IMenuTwo('Mouse','Keyboard','Input how? ',1,1) 
			if(inopt.eq.1) then 
				call show_node_mouse 
			else 
				call show_node_keyboard 
			endif 
		case (15)  
			inopt=my_IMenuTwo('Mouse','Keyboard','Input how? ',1,1) 
			if(inopt.eq.1) then 
				call show_area_mouse 
			else 
				call show_area_keyboard 
			endif 
		end select
	end do

end subroutine genedit_menu                                                         
!----------------------------------------------------------------------
subroutine gen_params_menu 
    use gb 
   	implicit none

	integer :: i
    real(dr) :: xm,ym 
    logical :: in_area, right
     
	integer :: iopt
	character(20) :: option_list(4)
	option_list=(/	'Info',  & 
					'Single area',  & 
					'Multiple areas',  & 
					'Hole'  &
				/)

	iopt=1
	do
		call vmenu(option_list,4,nwx,nwy,'GridGen Parameters','gen_params.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call show_area_mouse 
		case (2)  
			do 
				call mouse_show_read(xm,ym,right,'mkhole.mse') 
				if (right) exit
             
				aloop: do i=1,area 
					if(in_area(i,xm,ym)) then 
						eleng=elength(i) 
						if(.not. plan_view) y_eleng=y_elength(i) 
						stretch=stretch_factor(i) 
						ndrop=ndrop_rate(i) 
						if(plan_view) then 
							call elength1_input 
						else 
							call elength2_input 
						endif 
						elength(i)=eleng 
						if(.not. plan_view) y_elength(i)=y_eleng 
						stretch_factor(i)=stretch 
						ndrop_rate(i)=ndrop 
						exit aloop 
					endif 
				end do aloop 
			end do 
		case (3)  
			call p_area_menu 
			do i=1,area 
				if(check(area_is(i),chosen)) then 
					eleng=elength(i) 
					if(.not. plan_view) y_eleng=y_elength(i) 
					stretch=stretch_factor(i) 
					ndrop=ndrop_rate(i) 
					exit 
				endif 
			end do 
			if(plan_view) then 
				call elength1_input 
			else 
				call elength2_input 
			endif 
			do i=1,area 
				if(check(area_is(i),chosen)) then 
					elength(i)=eleng 
					if(.not. plan_view) y_elength(i)=y_eleng 
					stretch_factor(i)=stretch 
					ndrop_rate(i)=ndrop 
				endif 
			end do 
		case (4)  
			call make_hole 
		end select
    end do 

    abort=.false. 

end subroutine gen_params_menu                                                      
!----------------------------------------------------------------------
subroutine p_area_menu 
    use gb 
   	implicit none

	integer :: iopt
	character(10) :: option_list(3)
	option_list=(/	'Flip',  & 
					'Off',  & 
					'Area'  & 
				/) 
     
	iopt=1
	do
		call vmenu(option_list,3,nwx,nwy,'Pick area','apick.mnu',iopt) 
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call tog_a_all 
		case (2)  
			call tog_a_clr 
		case (3)  
			call tog_a 
		end select 
	end do
     
end subroutine p_area_menu                                                          
!----------------------------------------------------------------------
subroutine a_toggle(k) 
    use gb 
   	implicit none

	integer :: i,k
	real(dr) :: xc, yc

    select case (pick_mode) 
    case(toggle_it) 
        call toggle(area_is(k),chosen) 
         
    case(turn_it_off) 
        call clear(area_is(k),chosen) 
         
    case(turn_it_on) 
        call set(area_is(k),chosen) 
    end select 
     
    xc=0.0 
    yc=0.0 
    do i=1,nbn(k) 
        xc=xc+x(bn(k,i)) 
        yc=yc+y(bn(k,i)) 
    end do 
    xc=xc/nbn(k) 
    yc=yc/nbn(k) 
     
    if(check(area_is(k),chosen)) then 
        call plabel3(k,xc,yc,bnl_sz,yellow) 
    else 
        call plabel3(k,xc,yc,bnl_sz,white) 
    endif 
     
end subroutine a_toggle                                                             
!----------------------------------------------------------------------
subroutine tog_a 
    use gb 
    implicit none 
     
    integer :: i, in_area 
    logical :: right 
    real(dr) :: xm, ym 
     
    do 
        call mouse_show_read(xm,ym,right,'mkhole.mse') 
        if (right) exit 
         
        aloop: do i=1,area 
            if(in_area(i,xm,ym)) then 
                call a_toggle(i) 
                exit aloop 
            endif 
        end do aloop 
    end do 
     
end subroutine tog_a                                                                
!----------------------------------------------------------------------
subroutine tog_a_all 
    use gb 
   	implicit none

	integer :: k

    do  k=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        call a_toggle(k) 
    end do 

end subroutine tog_a_all                                                            
!----------------------------------------------------------------------
subroutine tog_a_clr 
    use gb 
   	implicit none

	integer :: i, k
	real(dr) :: xc, yc

    do  k=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        call clear(area_is(k),chosen) 
        xc=0.0 
        yc=0.0 
        do i=1,nbn(k) 
            xc=xc+x(bn(k,i)) 
            yc=yc+y(bn(k,i)) 
        end do 
        xc=xc/nbn(k) 
        yc=yc/nbn(k) 
         
        call plabel3(k,xc,yc,bnl_sz,white) 
         
    end do 

end subroutine tog_a_clr                                                            
!----------------------------------------------------------------------
subroutine check_save_gendat 
    use gb 
   	implicit none

    if(.not. saved) then 
        if(yesno(' Save changes to grid generation file? ',1)) then 
            call save_gendat 
        endif 
    endif 

end subroutine check_save_gendat                                                    
!----------------------------------------------------------------------
subroutine gen_outer_boundary 
    use gb 
   	implicit none

	integer :: i
    logical :: right 
	real :: tix, tiy

    tix=(gxmax-gxmin)/100.0 
    tiy=(gymax-gymin)/80.0 
    call mouse_show_read(x(1),y(1),right,'ob_strt.mse') 
    if(right) then 
        call IGrAreaClear 
        abort=.true. 
        return 
	endif

    call IGrColourN(white) 
    call IGrCharJustify('C') 
    call IGrCharSize(.2,.2) ! was 0.3 rgm
    call IGrCharOut(sngl(x(1)),sngl(y(1)),'o') 
    nn=2 
    abort=.false. 
    call IWinOpen(nwx,nwy,20,2) 
    
	do
		call rubber_line(x(nn-1),y(nn-1),x(nn),y(nn),right,'ob_end.mse') 
    
		if(abs(x(nn)-x(nn-1)).le.tix .and. abs(y(nn)-y(nn-1)).le.tiy) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
			cycle
		endif 
    
		call IGrColourN(pale_grey) 
		call IGrMoveTo(sngl(x(nn-1)),sngl(y(nn-1))) 
		call IGrLineTo(sngl(x(nn)),sngl(y(nn))) 
		call IGrColourN(white) 
		call IGrCharOut(sngl(x(nn)),sngl(y(nn)),'o') 
		if(.not. right) then 
			call new_node(nn,x(nn),y(nn)) 
			cycle 
		endif 
		call IWinClose(1) 
		if(nn.le.2) then 
			call IGrColourN(black) 
			call IGrMoveTo(sngl(x(nn-1)),sngl(y(nn-1))) 
			call IGrLineTo(sngl(x(nn)),sngl(y(nn))) 
			call IGrCharOut(sngl(x(nn)),sngl(y(nn)),'o') 
		else
			exit	
		endif 
	end do
    
	
	call IGrColourN(pale_grey) 
    call IGrMoveTo(sngl(x(nn)),sngl(y(nn))) 
    call IGrLineTo(sngl(x(1)),sngl(y(1))) 

    abort=.false. 
    call set_ob_dir 
     
    ! Set up outer boundary node list
    call reallocate_outer_boundary_arrays(nn) 
    onbn=nn 
    obn(0)=nn 
    do i=1,nn 
        obn(i)=i 
    end do 
     
    ! Copy outer boundary to area 1
    area=1 
    call reallocate_boundary_arrays(area,nn) 
    nbn(area)=onbn 
    do i=0,nbn(area) 
        bn(area,i)=obn(i) 
    end do 
    hole(1)=.false. 
    plot_area(1)=.true. 
     
end subroutine gen_outer_boundary                                                   
!----------------------------------------------------------------------
subroutine copy_old 
    use gb 
   	implicit none

	integer :: i, j

    open(8,file='tfile.tmp',status='unknown',form='formatted') 
	write(8,'(a)') title(1)
	write(8,*) nn,area
	write(8,*) plan_view
	WRITE(8,*) xmin,xmax,ymin,ymax
	write(8,*) scr_ratio
	write(8,*) segl_user

	do  i=1,nn
		write(8,*) x(i),y(i)
	end do

	nbn_max=0
	do i=1,area
		if(nbn(i) > nbn_max) nbn_max=nbn(i)
	end do

	write(8,*) onbn
	write(8,*) (obn(i),i=0,onbn)

	write(8,*) nbn_max

	do i=1,area
		if (plan_view) then
			write(8,*) elength(i)
		else
			write(8,*) elength(i), y_elength(i)
		endif
		write(8,*) stretch_factor(i)
		write(8,*) ndrop_rate(i)
		write(8,*) hole(i)
		write(8,*) nbn(i)
		write(8,'(8i10)') (bn(i,j),j=0,nbn(i))
	end do

    close(8) 

end subroutine copy_old                                                             
!----------------------------------------------------------------------
subroutine restore_old 
    use gb 
   	implicit none

	integer :: i, j

    open(8,file='tfile.tmp',status='unknown',form='formatted') 
	read(8,'(a)') title(1)
	read(8,*) nn,area
	read(8,*) plan_view
	read(8,*) xmin,xmax,ymin,ymax
	read(8,*) scr_ratio
	read(8,*) segl_user

	do  i=1,nn
		read(8,*) x(i),y(i)
	end do


	read(8,*) onbn
	read(8,*) (obn(i),i=0,onbn)

	read(8,*) nbn_max

	do i=1,area
		if (plan_view) then
			read(8,*) elength(i)
		else
			read(8,*) elength(i), y_elength(i)
		endif
		read(8,*) stretch_factor(i)
		read(8,*) ndrop_rate(i)
		read(8,*) hole(i)
		read(8,*) nbn(i)
		read(8,'(8i10)') (bn(i,j),j=0,nbn(i))
	end do

    close(8) 

end subroutine restore_old                                                          
!----------------------------------------------------------------------
subroutine make_hole 
    use gb 
    implicit none 
     
    integer :: i
    logical :: in_area 
    logical :: right 
    real(dr) xm,ym 
    !
    call IGrCharSize(.7,.7) 
    call IGrCharJustify('C') 
     
    do 
        call mouse_show_read(xm,ym,right,'mkhole.mse') 
        if (right) exit 
       
        aloop: do i=1,area 
            if(in_area(i,xm,ym)) then 
                hole(i)=.not. hole(i) 
                call write_area_boundary_as_dig(i) 
                call do_screen_plot 
                exit aloop 
            endif 
        end do aloop 
    end do 
     
end subroutine make_hole 
!----------------------------------------------------------------------
subroutine write_area_boundary_as_dig(i) 
    use gb 
   	implicit none

	integer :: i, j
     
    open(888,file='area.dig',status='unknown') 
    write(888,*) 'Area ',i 
    write(888,*) .true. 
    write(888,*) '-999. -999.' 
    do j=1,nbn(i) 
        write(888,*) x(bn(i,j)),y(bn(i,j)) 
    end do 
    write(888,*) '-999. -999.' 
    close(888) 

end subroutine write_area_boundary_as_dig                                           
!----------------------------------------------------------------------
subroutine write_all_area_boundary_as_dig
    use gb 
   	implicit none

	integer :: i, j
	character(3) :: str3
	character(80) :: fname
     
    do i=1,area
        write(str3,'(i3.3)') i
        fname='area_'//str3//'.dig'
		open(888,file=fname,status='unknown') 
		write(888,*) 'Area ',i 
		write(888,*) .true. 
		write(888,*) '-999. -999.' 
		do j=1,nbn(i) 
			write(888,*) x(bn(i,j)),y(bn(i,j)) 
		end do 
		write(888,*) '-999. -999.' 
		close(888) 
	enddo

end subroutine write_all_area_boundary_as_dig                                           
!----------------------------------------------------------------------
subroutine hash_marks(n1,n2) 
    use gb 
   	implicit none

	integer :: j, n2, n1, nels
	real :: hlength
    real(dr) :: x_off,y_off, d, d2, el, rmu 

    d=sqrt((x(n2)-x(n1))**2+(xy_ratio*(y(n2)-y(n1)))**2) 
    hlength=(gxmax-gxmin)*0.01 
    nels=nint(d/hlength) 
    x_off=-(y(n2)-y(n1))*xy_ratio 
    y_off=(x(n2)-x(n1))/xy_ratio 
    d2=sqrt(x_off**2+(xy_ratio*y_off)**2) 
    el=d2/hlength 
    x_off=x_off/el 
    y_off=y_off/el 
    call IGrMoveTo(sngl(x(n1)),sngl(y(n1))) 
    if (nels.gt.1) then 
        rmu=1.0/nels 
        do  j=1,nels-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
            call IGrMoveTo(sngl((1.0-rmu)*x(n1)+rmu*x(n2)),  & 
            sngl((1.0-rmu)*y(n1)+rmu*y(n2))) 
            call IGrLineToRel(sngl(x_off),sngl(y_off)) 
            rmu=rmu+1.0/nels 
        end do 
    endif 
    call IGrMoveTo(sngl(x(n2)),sngl(y(n2))) 

end subroutine hash_marks                                                           
!----------------------------------------------------------------------
subroutine refine_boundary 
    use gb 
   	implicit none

    
	integer :: i, j, k, l, n1, n2, nseg_old, nels, nelsx, nelsy, i1, i2, nn_add, inc, ii
	real :: eval, evalx, evaly
    real(dr) :: x1,x2,y1,y2,rmu,d, dx, dy

	logical prev_def
    integer us1,ds1 

    !     form a list of unique boundary segment pairs
    nseg=0 
    seg_node(:,:)=0 
    seg_area(:,:)=0 
     
    do  k=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        do i=0,nbn(k)-1  ! loop over area segments
			n1=bn(k,i) 
			n2=bn(k,i+1) 
			prev_def=.false. 
			do j=1,nseg 
				if (n1.eq.seg_node(j,2) .and. n2.eq.seg_node(j,1)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					prev_def=.true. 
					seg_area(j,2)=k 
					exit
				endif 
			end do
			if (.not. prev_def) then 
				call new_segment(nseg,n1,n2,k,0,0,0) 
			endif 
		end do
    end do 
     
    if(plan_view) then 
        call get_value('Element length? ',eval,frmt(nfrmt_gen)) 
    else 
        call get_value('X element length?',evalx,frmt(nfrmt_gen)) 
        call get_value('Y element length?',evaly,frmt(nfrmt_gen)) 
    endif 
     
    nseg_old=nseg 
    seg_loop:do i=1,nseg_old 
        us1=seg_node(i,1) 
        ds1=seg_node(i,2) 
        if(.not. check(node(us1),chosen) .or.  & 
        .not. check(node(ds1),chosen)) cycle seg_loop 
        x1=x(us1) 
        y1=y(us1) 
        x2=x(ds1) 
        y2=y(ds1) 
        if(plan_view) then 
            d=sqrt((x2-x1)**2+(y2-y1)**2) 
            nels=int(d/eval) 
        else 
            dx=abs(x2-x1) 
            nelsx=int(dx/evalx)+1 
            dy=abs(y2-y1) 
            nelsy=int(dy/evaly)+1 
            nels=max(nelsx,nelsy) 
        endif 
        if (nels.gt.1) then 
            rmu=1.0/nels 
            i1=nn+1 
            do  j=1,nels-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
                call new_node(nn,(1.0-rmu)*x1+rmu*x2,  & 
                (1.0-rmu)*y1+rmu*y2) 
                rmu=rmu+1.0/nels 
            end do 
            i2=nn 
            nn_add=(i2-i1)+1 
            k=seg_area(i,1) 
            inc=1 
            j=1 
            do
				call reallocate_boundary_arrays(k,nbn(k)+nn_add) 
				if (bn(k,j).eq.us1) then 
					do  l=nbn(k),j+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
						bn(k,l+nn_add)=bn(k,l) 
					end do 
					ii=j+1 
					do  l=i1,i2,inc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
						bn(k,ii)=l 
						ii=ii+1 
					end do 
					if(j.eq.nbn(k)) bn(k,0)=i2 
					nbn(k)=nbn(k)+nn_add 
					exit 
				endif 
				j=j+1 
			end do
            if (seg_area(i,2).ne.0) then 
                inc=-inc 
                k=seg_area(i,2) 
                j=1 
                do
					call reallocate_boundary_arrays(k,nbn(k)+nn_add) 
					if (bn(k,j).eq.ds1) then 
						do  l=nbn(k),j+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
							bn(k,l+nn_add)=bn(k,l) 
						end do 
						ii=j+1 
						do  l=i2,i1,inc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
							bn(k,ii)=l 
							ii=ii+1 
						end do 
						if(j.eq.nbn(k)) bn(k,0)=i1 
						nbn(k)=nbn(k)+nn_add 
						exit 
					endif 
					j=j+1 
                end do
            else 
                !         must be on outer boundary
                inc=1 
                j=1 
				do
					call reallocate_outer_boundary_arrays(onbn+nn_add) 
					if (obn(j).eq.us1) then 
						do  l=onbn,j+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
							obn(l+nn_add)=obn(l) 
						end do 
						ii=j+1 
						do  l=i1,i2,inc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
							obn(ii)=l 
							ii=ii+1 
						end do 
						if(j.eq.onbn) obn(0)=i2 
						onbn=onbn+nn_add 
						exit 
					endif 
					j=j+1 
                end do 
            endif 
        endif 
    end do seg_loop 
     
end subroutine refine_boundary                                                      
!----------------------------------------------------------------------
subroutine gen_vari_bnodes 
    use gb 
   	implicit none

	integer :: i, j, k, l, nseg_old, nd_new, nint, nel_new, i1, i2, nn_add, inc, ii
	real(dr) :: d, d1, d2, ds, dpair, duni, del_uni, rmu
	real :: fac1, fac2
	 
    integer us1,ds1 
    real(dr) :: x1,x2,y1,y2 
	real :: dum1, dum2, dum3
     
    call calc_segments 
     
    nseg_old=nseg 
    do  i=1,nseg_old                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
        us1=seg_node(i,1) 
        ds1=seg_node(i,2) 
        x1=x(us1) 
        y1=y(us1) 
        x2=x(ds1) 
        y2=y(ds1) 
        call krig_point(x(us1),y(us1),fac1,dum1,dum2,dum3) 
        call krig_point(x(ds1),y(ds1),fac2,dum1,dum2,dum3) 
        d=sqrt((x2-x1)**2+(y2-y1)**2) ! seg length
         
        eleng=elength(seg_area(i,1)) 
        stretch=stretch_factor(seg_area(i,1)) 
        ndrop=ndrop_rate(seg_area(i,1)) 
        if(seg_area(i,2) /= 0) then 
            if(elength(seg_area(i,1)) > elength(seg_area(i,2))) then 
                eleng=elength(seg_area(i,2)) 
            endif 
            if(stretch_factor(seg_area(i,1)) <  & 
            stretch_factor(seg_area(i,2))) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
                stretch=stretch_factor(seg_area(i,2)) 
            endif 
        end if		 
         
        d1=eleng*fac1 ! first element length
        d2=eleng*fac2 ! second element length
        ds=min(d1,d2) 
        if(d.gt.ds*2.) then ! at least one new node
            dpair=d1+d2 ! pair length
            nd_new=2*nint(d/dpair)-1 ! # of new nodes in seg
            nel_new=nd_new+1 ! # of subsegs
            duni=d/nel_new ! uniform length of sub segs
            del_uni=(d2-d1)/nel_new 
            i1=nn+1 
            k=nel_new/2 
            rmu=0.0 
            do  j=1,nel_new -1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
                rmu=rmu+(duni-del_uni*k)/d 
                call new_node(nn,x1*(1.0-rmu)+x2*rmu,y1*(1.0-rmu)+y2*rmu) 
                call draw_node(nn,red,sn_sz) 
                k=k-1 
                if(k.eq.0) k=k-1 
            end do 
             
            i2=nn 
            nn_add=(i2-i1)+1 
            k=seg_area(i,1) 
            inc=1 
            j=1 
			do
				call reallocate_boundary_arrays(k,nbn(k)+nn_add) 
				if (bn(k,j).eq.us1) then 
					do  l=nbn(k),j+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
						bn(k,l+nn_add)=bn(k,l) 
					end do 
					ii=j+1 
					do  l=i1,i2,inc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
						bn(k,ii)=l 
						ii=ii+1 
					end do 
					if(j.eq.nbn(k)) bn(k,0)=i2 
					nbn(k)=nbn(k)+nn_add 
					exit 
				endif 
				j=j+1 
			end do
            if (seg_area(i,2).ne.0) then 
                inc=-inc 
                k=seg_area(i,2) 
                j=1 
				do
					call reallocate_boundary_arrays(k,nbn(k)+nn_add) 
					if (bn(k,j).eq.ds1) then 
						do  l=nbn(k),j+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
							bn(k,l+nn_add)=bn(k,l) 
						end do 
						ii=j+1 
						do  l=i2,i1,inc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
							bn(k,ii)=l 
							ii=ii+1 
						end do 
						if(j.eq.nbn(k)) bn(k,0)=i1 
						nbn(k)=nbn(k)+nn_add 
						exit
					endif 
					j=j+1 
				end do
            else 
                !         must be on outer boundary
                inc=1 
                j=1 
                do
					call reallocate_outer_boundary_arrays(onbn+nn_add) 
					if (obn(j).eq.us1) then 
						do  l=onbn,j+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
							obn(l+nn_add)=obn(l) 
						end do 
						ii=j+1 
						do  l=i1,i2,inc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
							obn(ii)=l 
							ii=ii+1 
						end do 
						if(j.eq.onbn) obn(0)=i2 
						onbn=onbn+nn_add 
						exit
					endif 
					j=j+1 
				end do
            endif 
        endif 
    end do 

end subroutine gen_vari_bnodes                                                      
!----------------------------------------------------------------------
subroutine plot_gendat 
    use gb 
   	implicit none

	integer :: i, k
	real(dr) :: xc, yc

    !     Draw area boundaries, hash if hole
    call IGrColourN(ncol_ab) 
    call IGrCharJustify('C') 
    do k=1,area 
        if(bn(k,0) == 0) then		 ! addline
            call IGrColourN(cyan) 
            call IGrMoveTo(sngl(x(bn(k,1))),sngl(y(bn(k,1)))) 
            do i=2,nbn(k) 
                call IGrLineTo(sngl(x(bn(k,i))),sngl(y(bn(k,i)))) 
                if (hole(k)) then 
                    call hash_marks(bn(k,i-1),bn(k,i)) 
                endif 
            end do 
        else 
            call IGrColourN(ncol_ab) 
            call IGrMoveTo(sngl(x(bn(k,0))),sngl(y(bn(k,0)))) 
            xc=0.0 
            yc=0.0 
            do i=1,nbn(k) 
                call IGrLineTo(sngl(x(bn(k,i))),sngl(y(bn(k,i)))) 
                if (hole(k)) then 
                    call hash_marks(bn(k,i-1),bn(k,i)) 
                endif 
                xc=xc+x(bn(k,i)) 
                yc=yc+y(bn(k,i)) 
            end do 
            xc=xc/nbn(k) 
            yc=yc/nbn(k) 
            call plabel3(k,xc,yc,bnl_sz,white) 
        end if 
    end do	 

    !     Plot all nodes
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        call draw_node(i,ncol_nd,sn_sz) 
    end do 

end subroutine plot_gendat                                                          
!----------------------------------------------------------------------
subroutine zoom_worst(p_node,tix,tiy) 
    use gb 
   	implicit none

	integer :: p_node 
    real :: tix, tiy
	real :: gxrel, gyrel    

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
    endif 
    gxmin=x(p_node)-tix 
    gxmax=x(p_node)+tix 
    gymin=y(p_node)-tiy 
    gymax=y(p_node)+tiy 
    xtit(1)=gxrel(.2) 
    ytit(1)=gyrel(1.23) 
    xstart=gxmin 
    xend=gxmax 
    xinc=(gxmax-gxmin)/5.0 
    xax_y=gyrel(-.1) 
    xaxl_x=gxrel(.5) 
    xaxl_y=gyrel(-.20) 
    xtic=(gymax-gymin)*0.012 
    xaxtl_y=gyrel(-.14) 
    xaxtl_sz=0.8 
    ystart=gymin 
    yend=gymax 
    yinc=(gymax-gymin)/5.0 
    yax_x=gxrel(-.1) 
    yaxl_x=gxrel(-.19) 
    yaxl_y=gyrel(.5) 
    ytic=(gxmax-gxmin)*0.01 
    yaxtl_x=gxrel(-.116) 
    yaxtl_sz=0.8 
    tix=(gxmax-gxmin)/50.0 
    tiy=(gymax-gymin)/40.0 
    zoomed=.true. 
    call screen_scale 

end subroutine zoom_worst                                                           
!----------------------------------------------------------------------
subroutine show_worst(nd1,nd2,seg_l) 
    use gb 
   	implicit none

	integer :: nd1, nd2

    real(dr) seg_l 

    call InPopup('ON') 
    call IGrCharSize(.4,.4) 
    call mess_laf 
    call IWinOpen(999,1,54,5) 

    call IWinOutStringXY(2,1,'NODE      #            X-COORD  & 
    Y-COORD') 
    call IWinOutStringXY(2,2,'Blue') 
    call IWinOutIntegerXY(8,2,nd1,5) 
    call IWinOutDoubleXY(14,2,x(nd1),frmt(nfrmt_gen)) 
    call IWinOutDoubleXY(34,2,y(nd1),frmt(nfrmt_gen)) 
    call IWinOutStringXY(2,3,'Yellow') 
    call IWinOutIntegerXY(8,3,nd2,5) 
    call IWinOutDoubleXY(14,3,x(nd2),frmt(nfrmt_gen)) 
    call IWinOutDoubleXY(34,3,y(nd2),frmt(nfrmt_gen)) 

    call IWinOutStringXY(2,4,'Separation ') 
    call IWinOutDoubleXY(13,4,seg_l,frmt(nfrmt_gen)) 
    call IWinOutCentre(5,'Press any key to continue') 
    call key_pause 
    call IGrPlotMode('N') 
    call IWinClose(1) 

end subroutine show_worst                                                           
!----------------------------------------------------------------------
subroutine fix_short_segs 
    use gb 
   	implicit none

    integer :: i, j, k, nskip_seg, nseg_min, nd1, nd2
	real :: tix, tiy
	real(dr) :: x1,y1,x2,y2,seg_l, seg_lmin 
	logical :: has_drop, has_keep
    logical, allocatable :: skip_seg(:) 
    integer, allocatable :: skip_seg_node(:,:) 

	integer :: iopt
	character(15) :: option_list(7)
	option_list=(/	'Info', &
					'Blue', &
					'Yellow', &
					'Average', &
					'Skip', &
					'Zoom', &
					'Undo' &
				/) 
     
     
    tix=(gxmax-gxmin)/50.0 
    tiy=(gymax-gymin)/40.0 
    nskip_seg=0 
     
    loop40: do 
		call calc_segments 
		if(allocated(skip_seg)) deallocate(skip_seg,skip_seg_node)
		allocate(skip_seg(nseg),skip_seg_node(nseg,2))	 
		call check_alloc(ialloc,'Closest node check') 

     
		do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
			skip_seg(i)=.false. 
			do  j=1,nskip_seg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				if(seg_node(i,1).eq.skip_seg_node(j,1) .and.  & 
				seg_node(i,2).eq.skip_seg_node(j,2)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					skip_seg(i)=.true. 
				endif 
			end do 
		end do 
     
		! find next segment
		loop30: do
			seg_lmin=1.e20 
			do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
				if(.not. skip_seg(i)) then 
					x1=x(seg_node(i,1)) 
					y1=y(seg_node(i,1)) 
					x2=x(seg_node(i,2)) 
					y2=y(seg_node(i,2)) 
					seg_l=sqrt((x1-x2)**2+(y1-y2)**2) 
					if(seg_l.lt.seg_lmin) then 
						nseg_min=i 
						seg_lmin=seg_l 
					endif 
				endif 
			end do 
     
			if(zoomed) then 
				call restore_plot 
				tix=(gxmax-gxmin)/50.0 
				tiy=(gymax-gymin)/40.0 
				!        call do_screen_plot
			else 
				call do_screen_plot 
			endif 
			nd1=seg_node(nseg_min,1) 
			nd2=seg_node(nseg_min,2) 
			call draw_node(nd1,blue,sn_sz) 
			call draw_node(nd2,yellow,sn_sz) 
     
			! test to see if seg is in an area which only has 3 boundary nodes
			! If it is, set skip_seg and move on
			do k=1,area 
				has_drop=.false. 
				has_keep=.false. 
				do i=1,nbn(k) 
					if (bn(k,i).eq.nd1 .or. bn(k,i)==nd2) then 
						if(nbn(k) == 3) then 
							skip_seg(nseg_min)=.true. 
							nskip_seg=nskip_seg+1 
							skip_seg_node(nskip_seg,1)=seg_node(nseg_min,1) 
							skip_seg_node(nskip_seg,2)=seg_node(nseg_min,2) 
							!call mess_wait('Skip segment in 3 node area')
							if(nskip_seg.lt.nseg) then 
								cycle loop30 
							else 
								exit loop40
							endif 
						endif 
					endif 
				end do 
			end do 
     
     
			iopt=1
			loop10: do
				call vmenu(option_list,7,nwx,nwy,'Fix','gen_fix.mnu',iopt) !fred help file out of date
				select case(iopt)
				case (99)  ! user escaped from menu
					exit loop40
				case (1)
					call show_worst(nd1,nd2,seg_lmin) 
				case (2)  
					!       blue keep, drop nd2
					call copy_old 
					call drop_node(nd2,nd1) 
					cycle loop40 
				case (3)  
					!       yellow keep, drop nd1
					call copy_old 
					call drop_node(nd1,nd2) 
					cycle loop40 
				case (4)  
					!       move blue node to midpoint and drop yellow node
					call copy_old 
					x(nd1)=(x(nd1)+x(nd2))/2. 
					y(nd1)=(y(nd1)+y(nd2))/2. 
					call drop_node(nd2,nd1) 
					cycle loop40 
				case (5)  
					nskip_seg=nskip_seg+1 
					skip_seg_node(nskip_seg,1)=seg_node(nseg_min,1) 
					skip_seg_node(nskip_seg,2)=seg_node(nseg_min,2) 
					skip_seg(nseg_min)=.true. 
					if(zoomed) then 
						call restore_plot 
						tix=(gxmax-gxmin)/50.0 
						tiy=(gymax-gymin)/40.0 
						call do_screen_plot 
						!          call plot_cut
					else 
						call draw_node(nd1,red,sn_sz) 
						call draw_node(nd2,red,sn_sz) 
					endif 
					cycle loop30 
				case (6)  
					call zoom_worst(nd1,tix,tiy) 
					call do_screen_plot 
					call draw_node(nd1,blue,sn_sz) 
					call draw_node(nd2,yellow,sn_sz) 
				case (7)  
					call restore_old 
					call do_screen_plot 
				end select
			end do loop10	 
			if(nskip_seg.ge.nseg) exit loop30 
		end do loop30

	end do loop40
	
	if(zoomed) then 
		call restore_plot 
		tix=(gxmax-gxmin)/50.0 
		tiy=(gymax-gymin)/40.0 
		call do_screen_plot 
	endif 
 
    deallocate(skip_seg,skip_seg_node)	 
     
end subroutine fix_short_segs                                                       
!----------------------------------------------------------------------
subroutine cut_area 
    use gb 
   	implicit none

	real :: tix, tiy
    logical :: right

    tix=(gxmax-gxmin)/100.0 
    tiy=(gymax-gymin)/80.0 
    call IGrCharJustify('C') 
     
    xcut(:)=0.0 
    ycut(:)=0.0 
     
    call mouse_show_read(xcut(1),ycut(1),right,'cut_strt.mse') 
    call IGrCharSize(.2,.2) ! was 0.3 rgm
    if(right) return 
    call IGrColourN(white) 
    call IGrCharOut(sngl(xcut(1)),sngl(ycut(1)),'o') 
    ncut=2 
    call IWinOpen(nwx,nwy,20,2) 
    
	do
		call rubber_line(xcut(ncut-1),ycut(ncut-1),xcut(ncut),ycut(ncut),right,'cut_end.mse')

		if(abs(xcut(ncut)-xcut(ncut-1)).le.tix .and. abs(ycut(ncut)-ycut(ncut-1)).le.tiy) cycle                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 

		call IGrColourN(pale_grey) 
		call IGrMoveTo(sngl(xcut(ncut-1)),sngl(ycut(ncut-1))) 
		call IGrLineTo(sngl(xcut(ncut)),sngl(ycut(ncut))) 
		call IGrColourN(white) 
		call IGrCharOut(sngl(xcut(ncut)),sngl(ycut(ncut)),'o') 
		call IGrColourN(pale_grey) 
		call IGrMoveTo(sngl(xcut(ncut-1)),sngl(ycut(ncut-1))) 
		call IGrLineTo(sngl(xcut(ncut)),sngl(ycut(ncut))) 
		call IGrColourN(white) 
		call IGrCharOut(sngl(xcut(ncut)),sngl(ycut(ncut)),'o') 

		if(right) exit 

		ncut=ncut+1 
		call reallocate_cut_arrays(ncut) 
	
	end do
    
	call IWinClose(1) 
    call add_cut

end subroutine cut_area                                                             
!----------------------------------------------------------------------
subroutine plot_cut 
    use gb 
   	implicit none

	integer :: i, j
	real :: sunit

    call IGrFillPattern(4,0,0) 
    sunit=(gxmax-gxmin)/100.0 
    call IMouseCursorHide 
    do  i=1,n_int                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
        call IGrColourN(yellow) 
        call IGrCircle(sngl(xi(i)),sngl(yi(i)),sunit*sn_sz) 
        call IGrMoveTo(sngl(xi(i)),sngl(yi(i))) 
        if(i.lt.n_int) then 
            do  j=nct(i)+1,nct(i+1)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          
                call IGrColourN(pale_grey) 
                call IGrLineTo(sngl(xcut(j)),sngl(ycut(j))) 
                call IGrColourN(red) 
                call IGrCircle(sngl(xcut(j)),sngl(ycut(j)),sunit*sn_sz) 
                call IGrMoveTo(sngl(xcut(j)),sngl(ycut(j))) 
            end do 
            call IGrColourN(pale_grey) 
            call IGrLineTo(sngl(xi(i+1)),sngl(yi(i+1))) 
        endif 
    end do 
    call IMouseCursorShow 

end subroutine plot_cut                                                             
!----------------------------------------------------------------------
subroutine plan_view_gen 
    use gb 
   	implicit none

	integer :: k, nes

	real(dr) :: t1, t2

    call plan_form 
    if(abort) return 

    plan_view=.true. 
    scr_ratio=1.0 
     
    nn=2 
     
    call plot_defaults 
    call plot_xax 
    call plot_yax 
    call gen_outer_boundary 
    saved=.false. 
    if(abort) return 
    entry plan_view_gen2 

    genedit: do
		call genedit_menu 
		if(abort) return 
		call copy_old 
		if(do_grade) then 
			call gen_vari_bnodes 
		else 
			call gen_uni_bnodes 
		endif 
		ne=0 
		call IWinOpen(999,1,40,4) 

		call cpu_time(t1)
		do  k=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
			if (.not. hole(k)) then 
				call IWinOutStringXY(2,1,'Filling area:') 
				call IWinOutIntegerXY(14,1,k,7) 
				nes=ne+1 
				call gen_convex(k) 
				if(abort) then
					call restore_old
					call do_screen_plot 
					cycle genedit
				endif
			endif 
		end do 
		call IWinClose(1)

		call cpu_time(t2)
		
		if (yesno(' Regenerate? ',1)) then 
			call restore_old 
			call do_screen_plot 
		else
			exit 
		endif 
	end do genedit

	call plot_defaults 
    saved=.false. 
    do_gendat=.false. 
    have_grid=.true. 
    call do_screen_plot 

	call IWinOpen(999,1,40,2) 
	call IWinOutStringXY(1,1,'Time to generate (seconds): ') 
	call IWinOutDoubleXY(1,2,t2-t1,frmt(nfrmt_gen)) 
	call key_pause 
	call IWinClose(1)


end subroutine plan_view_gen                                                        
!----------------------------------------------------------------------
subroutine plan_form 
    use gb 
   	implicit none

    external irr_form_chk 
	integer :: kexit

    abort=.false. 

    !     initialize defaults
    if (.not. plan_in_rpt) then 
        title(1)=' '
        pxmin=0. 
        pxmax=500. 
        pymin=0. 
        pymax=300. 
        pelength=(pxmax-pxmin)/25. 
    endif 
     
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(0,0,50,21) 
    call IFormLoad('w',formdir(:frmlen)//'plan.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutDouble(501,pxmin,frmt(nfrmt_gen)) 
    call IFormPutDouble(502,pxmax,frmt(nfrmt_gen)) 
    call IFormPutDouble(503,pymin,frmt(nfrmt_gen)) 
    call IFormPutDouble(504,pymax,frmt(nfrmt_gen)) 
    call IFormPutReal(505,pelength,frmt(nfrmt_gen)) 
    call IFormPutString(506,title(1)) 
    call IFormShow 
    ifinit = 506 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,irr_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('plan.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IFormGetDouble(501,pxmin) 
			call IFormGetDouble(502,pxmax) 
			call IFormGetDouble(503,pymin) 
			call IFormGetDouble(504,pymax) 
			call IFormGetReal(505,pelength) 
			call IFormGetString(506,title(1)) 
			call IWinClose(1) 
			plan_in_rpt=.true. 
         
			nn=2 
			x(1)=pxmin 
			x(2)=pxmax 
			y(1)=pymin 
			y(2)=pymax   
			elength(:)=pelength 
			exit
		end select
	end do

end subroutine plan_form                                                            
!----------------------------------------------------------------------
subroutine irr_form_chk(ifield,iexitk) 
    use gb 
   	implicit none

	integer :: ifield,iexitk
	real :: pelength_f, cymin_f, cymax_f, cy_elength_f
	real(dr) :: pxmin_f, pxmax_f, pymin_f, pymax_f 

	select case (ifield)
    case (501) 
        call IFormGetDouble(501,pxmin_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.0,frmt(nfrmt_gen)) 
        else if(pxmin_f.lt.val_min) then 
            call warn_wait('X minimum too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_min,frmt(nfrmt_gen)) 
        else if(pxmin_f.gt.val_max) then 
            call warn_wait('X minimum too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetDouble(502,pxmax_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutreal(502,500.0,frmt(nfrmt_gen)) 
        else if(pxmax_f.gt.val_max) then 
            call warn_wait('X maximum too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(502,val_max,frmt(nfrmt_gen)) 
        endif 
    case (503)
        call IFormGetDouble(503,pymin_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,0.0,frmt(nfrmt_gen)) 
        else if(pymin_f.lt.val_min) then 
            call warn_wait('Y minimum too small...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_min,frmt(nfrmt_gen)) 
        else if(pymin_f.gt.val_max) then 
            call warn_wait('Y minimum too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    case (504) 
        call IFormGetDouble(504,pymax_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,300.0,frmt(nfrmt_gen)) 
        else if(pymax_f.gt.val_max) then 
            call warn_wait('Y maximum too big...will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,val_max,frmt(nfrmt_gen)) 
        endif 
    case (505) 
        call IFormGetDouble(501,pxmin_f) 
        call IFormGetDouble(502,pxmax_f) 
        call IFormGetReal(505,pelength_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutDouble(505,(pxmax_f-pxmin_f)/25.,frmt(nfrmt_gen)) 
        else if(pelength_f.le.0.) then 
            call warn_wait('Element length <= 0 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutDouble(505,(pxmax_f-pxmin_f)/25.,frmt(nfrmt_gen)) 
        else if((pxmax_f-pxmin_f)/pelength_f.gt.100.0) then 
            call warn_wait('CAUTION: Element length is small') 
        endif 
    case (507)  
        call IFormGetReal(503,cymin_f) 
        call IFormGetReal(504,cymax_f) 
        call IFormGetReal(507,cy_elength_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,(cymax_f-cymin_f)/25.,frmt(nfrmt_gen)) 
        else if(cy_elength_f.le.0.) then 
            call warn_wait('Element length <= 0 ... will reset') 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,(cymax_f-cymin_f)/25.,frmt(nfrmt_gen)) 
        else if((cymax_f-cymin_f)/cy_elength_f.gt.100.0) then 
            call warn_wait('CAUTION: Y Element length is small') 
        endif 
    end select 
    !
    if(ifield.ne.501) then 
        call IFormGetDouble(501,pxmin_f) 
        call IFormGetDouble(502,pxmax_f) 
        if(pxmax_f.le.pxmin_f) then 
            call warn_wait('X maximum <= X minimum') 
            iexitk=0 
            ifield=501 
            return 
        endif 
    endif 
    if(ifield.ne.503) then 
        call IFormGetDouble(503,pymin_f) 
        call IFormGetDouble(504,pymax_f) 
        if(pymax_f.le.pymin_f) then 
            call warn_wait('Y maximum <= Y minimum') 
            iexitk=0 
            ifield=503 
            return 
        endif 
    endif 

end subroutine irr_form_chk                                                         
!----------------------------------------------------------------------
subroutine cross_gen 
    use gb 
   	implicit none

	integer :: i, k, nes

    call cross_form 
    if(abort) return 
    !
    plan_view=.false. 
     
    call plot_defaults 
    call plot_xax 
    call plot_yax 
    call gen_outer_boundary 
    call check_save_gendat 
    if(abort) return 
    entry cross_gen2 

	do
		call genedit_menu 
		if(abort) return 
     
		scr_ratio=elength(1)/y_elength(1) 
		!scr_ratio=1.0 !elength/y_elength
		call copy_old 
		do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			y(i)=y(i)*scr_ratio 
		end do 
		gymax=gymax*scr_ratio 
		call plot_defaults 
		call screen_scale 
		call do_screen_plot 
		if(do_grade) then 
			call gen_vari_bnodes 
		else 
			call gen_uni_bnodes 
		endif 
     
		ne=0 
		do  k=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
			if(.not. hole(k)) then 
				nes=ne+1 
				call gen_convex(k) 
			endif 
		end do 
     
		do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			y(i)=y(i)/scr_ratio 
		end do 
     
		gymax=gymax/scr_ratio 
		call plot_defaults 
		call screen_scale 
		if (yesno(' Regenerate? ',1)) then 
			call restore_old 
			call do_screen_plot 
		else
			exit
		endif 
	end do

    call plot_defaults 
    saved=.false. 
    do_gendat=.false. 
    have_grid=.true. 
    call do_screen_plot 

end subroutine cross_gen                                                            
!----------------------------------------------------------------------
subroutine cross_form 
    use gb 
   	implicit none

    external irr_form_chk 
	integer :: kexit

    abort=.false. 

    !     initialize defaults
    if (.not. cross_in_rpt) then 
        title(1)=' ' 
        cxmin=0. 
        cxmax=500. 
        cymin=0. 
        cymax=50. 
        celength=(cxmax-cxmin)/25. 
        cy_elength=(cymax-cymin)/25. 
    endif 
     
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,51,22) 
    call IFormLoad('w',formdir(:frmlen)//'cross.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutDouble(501,cxmin,frmt(nfrmt_gen)) 
    call IFormPutDouble(502,cxmax,frmt(nfrmt_gen)) 
    call IFormPutDouble(503,cymin,frmt(nfrmt_gen)) 
    call IFormPutDouble(504,cymax,frmt(nfrmt_gen)) 
    call IFormPutReal(505,celength,frmt(nfrmt_gen)) 
    call IFormPutReal(507,cy_elength,frmt(nfrmt_gen)) 
    call IFormPutString(506,title(1)) 
    call IFormShow 
    ifinit = 506 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,irr_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('cross.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IFormGetDouble(501,cxmin) 
			call IFormGetDouble(502,cxmax) 
			call IFormGetDouble(503,cymin) 
			call IFormGetDouble(504,cymax) 
			call IFormGetReal(505,celength) 
			call IFormGetReal(507,cy_elength) 
			call IFormGetString(506,title(1)) 
			call IWinClose(1) 
			cross_in_rpt=.true. 
			nn=2 
			x(1)=cxmin 
			x(2)=cxmax 
			y(1)=cymin 
			y(2)=cymax 
			elength(:)=celength 
			y_elength(:)=cy_elength 
			exit
		end select
	end do

end subroutine cross_form                                                           
!----------------------------------------------------------------------
subroutine rect_gen 
    use gb 
   	implicit none

	integer :: i, j, k, n1, n2, n3, n4

    real(dr) :: xcur, ycur 

	do
		call rect_form 
		if(abort) return 

		!     generate node coordinates
		xinc=(gxmax-gxmin)/(nx-1) 
		yinc=(gymax-gymin)/(ny-1) 

		if(number_y_first) then
			xcur=gxmin 
     
			nn=0 
     
			do  i=1,nx                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
				ycur=gymin 
				do  j=1,ny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
					call new_node(nn,xcur,ycur) 
					ycur=ycur+yinc 
				end do 
				xcur=xcur+xinc 
			end do 

			!     generate element incidences
			ne=0 
			do  i=1,ny-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
				k=i 
				do  j=1,nx-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
					call add_element(ne,k,k+ny,k+1,1) 
					call add_element(ne,k+ny,k+ny+1,k+1,1) 
					k=k+ny 
				end do 
			end do 

			!     generate outer boundary node list
			n1=1 
			n2=(nx-1)*ny+1 
			n3=nn 
			n4=ny 
			onbn=0 
			do  i=n1,n2-ny,ny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
				call new_obnd_node(onbn,i) 
			end do 
			do  i=n2,n3-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
				call new_obnd_node(onbn,i) 
			end do 
			do  i=n3,n4+ny,-ny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
				call new_obnd_node(onbn,i) 
			end do 
			do  i=n4,n1+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
				call new_obnd_node(onbn,i) 
			end do 
	
			obn(0)=n1+1 
	
		else
			ycur=gymin 
     
			nn=0 
     
			do  i=1,ny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
				xcur=gxmin 
				do  j=1,nx                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
					call new_node(nn,xcur,ycur) 
					xcur=xcur+xinc 
				end do 
				ycur=ycur+yinc 
			end do 

			!     generate element incidences
			ne=0 
			do  i=1,ny-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
				do  j=1,nx-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
					k=j+(i-1)*nx 
					call add_element(ne,k,k+1,k+nx,1) 
					call add_element(ne,k+1,k+1+nx,k+nx,1) 
					k=k+1 
				end do 
			end do 

			!     generate outer boundary node list
			n1=1 
			n2=nx 
			n3=nn 
			n4=(ny-1)*nx+1 
			onbn=0 
			do  i=n1,n2-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
				call new_obnd_node(onbn,i) 
			end do 
			do  i=n2,n3-nx,nx                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
				call new_obnd_node(onbn,i) 
			end do 
			do  i=n3,n4+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
				call new_obnd_node(onbn,i) 
			end do 
			do  i=n4,n1+nx,-nx                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
				call new_obnd_node(onbn,i) 
			end do 
			obn(0)=n1+nx 
		endif

		!     Make area 1 though may not be used
		call reallocate_boundary_arrays(1,onbn) 
		nbn(1)=onbn 
		do  j=0,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
			bn(1,j)=obn(j) 
		end do 

		area=1 
		plan_view=.true. 
		call plot_defaults 
		call do_screen_plot 
		saved=.false. 
		have_grid=.true. 
		if (yesno(' Regenerate? ',1)) then 
			call IMouseCursorHide 
			call IGrAreaClear 
		else
			exit
		endif 
	end do

end subroutine rect_gen                                                             
!----------------------------------------------------------------------
subroutine rect_form 
    use gb 
   	implicit none

    external rect_form_chk 
	integer :: kexit

    abort=.false. 

    !     initialize defaults
    if (.not. rect_in_rpt) then 
        title(1)=' ' 
        uxmin=0. 
        uxmax=100.0 
        nx=11 
        uymin=0. 
        uymax=100.0 
        ny=11
		number_y_first=.true.
    endif 
     
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,24) 
    call IFormLoad('w',formdir(:frmlen)//'rect.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutDouble(501,uxmin,frmt(nfrmt_gen)) 
    call IFormPutDouble(502,uxmax,frmt(nfrmt_gen)) 
    call IFormPutInteger(505,nx) 
    call IFormPutDouble(503,uymin,frmt(nfrmt_gen)) 
    call IFormPutDouble(504,uymax,frmt(nfrmt_gen)) 
    call IFormPutInteger(507,ny) 
	call iplt_set(iplt,number_y_first) 
	call IFormPutMenu(508,yn,2,iplt) 
    call IFormPutString(506,title(1)) 
    call IFormShow 
    ifinit = 506 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,rect_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('rectangl.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IFormGetDouble(501,uxmin) 
			call IFormGetDouble(502,uxmax) 
			call IFormGetInteger(505,nx) 
			call IFormGetDouble(503,uymin) 
			call IFormGetDouble(504,uymax) 
			call IFormGetInteger(507,ny) 
			call IFormGetMenu(508,iplt) 
			call flag_set(iplt,number_y_first) 
			call IFormGetString(506,title(1)) 
			call IWinClose(1) 
			rect_in_rpt=.true. 
			gxmin=uxmin 
			gxmax=uxmax 
			gymin=uymin 
			gymax=uymax 
			exit
		end select
	end do

end subroutine rect_form                                                            
!----------------------------------------------------------------------
subroutine rect_form_chk(ifield,iexitk) 
    use gb 
   	implicit none

	integer :: ifield,iexitk, ny_f, nx_f
    real(dr) :: uxmin_f, uxmax_f, uymin_f, uymax_f 

    select case (ifield)
	case (501) 
        call IFormGetDouble(501,uxmin_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.0,frmt(nfrmt_gen)) 
        else if(uxmin_f.lt.val_min) then 
            call warn_wait('X minimum too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_min,frmt(nfrmt_gen)) 
        else if(uxmin_f.gt.val_max) then 
            call warn_wait('X minimum too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetDouble(501,uxmin_f) 
        call IFormGetDouble(502,uxmax_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,100.0,frmt(nfrmt_gen)) 
        else if(uxmax_f.gt.val_max) then 
            call warn_wait('X maximum too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(502,val_max,frmt(nfrmt_gen)) 
        endif 
    case (503)  
        call IFormGetDouble(503,uymin_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,0.0,frmt(nfrmt_gen)) 
        else if(uymin_f.lt.val_min) then 
            call warn_wait('Y minimum too small...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_min,frmt(nfrmt_gen)) 
        else if(uymin_f.gt.val_max) then 
            call warn_wait('Y minimum too big...will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    case (504) 
        call IFormGetDouble(503,uymin_f) 
        call IFormGetDouble(504,uymax_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,100.0,frmt(nfrmt_gen)) 
        else if(uymax_f.gt.val_max) then 
            call warn_wait('Y maximum too big...will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,val_max,frmt(nfrmt_gen)) 
        endif 
    case (505)  
        call IFormGetInteger(507,ny_f) 
        call IFormGetInteger(505,nx_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,11) 
        else if(nx_f.le.1) then 
            call warn_wait('NX <= 1 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,2) 
        endif 
    case (507)  
        call IFormGetInteger(505,nx_f) 
        call IFormGetInteger(507,ny_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=507 
            call IFormPutInteger(507,11) 
        else if(ny_f.le.1) then 
            call warn_wait('NY <= 1 ... will reset') 
            iexitk=0 
            ifield=507 
            call IFormPutInteger(507,2) 
        endif 
    end select 

    if(ifield.ne.501) then 
        call IFormGetDouble(501,uxmin_f) 
        call IFormGetDouble(502,uxmax_f) 
        if(uxmax_f.le.uxmin_f) then 
            call warn_wait('X maximum <= X minimum') 
            iexitk=0 
            ifield=501 
            return 
        endif 
    endif 
    if(ifield.ne.503) then 
        call IFormGetDouble(503,uymin_f) 
        call IFormGetDouble(504,uymax_f) 
        if(uymax_f.le.uymin_f) then 
            call warn_wait('Y maximum <= Y minimum') 
            iexitk=0 
            ifield=503 
            return 
        endif 
    endif 

end subroutine rect_form_chk                                                        
!----------------------------------------------------------------------
subroutine wedge_gen 
    use gb 
   	implicit none

    integer :: i, j, k, n1, n2, n3, n4
	real(dr) :: xcur, xfac, rinc, rcur 
    
    do
		call wedge_form 
		if(abort) return 
    
		!     generate node coordinates
		xfac=10.0**(log10(o_radius/i_radius)/(nnedge-1)) 
		rinc=arc/(nnarc-1) 
		xcur=i_radius 
     
		nn=0 
     
		do  i=1,nnedge                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
			rcur=0.0 
			do  j=1,nnarc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
				call new_node(nn,xcur*cos(rcur*PI/180.0),  & 
				xcur*sin(rcur*PI/180.0)) 
				rcur=rcur+rinc 
			end do 
			xcur=xcur*xfac 
		end do 

		!     generate element incidences
		ne=0 
		do  i=1,nnarc-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
			k=i 
			do  j=1,nnedge-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				call add_element(ne,k,k+nnarc,k+1,1) 
				call add_element(ne,k+nnarc,k+nnarc+1,k+1,1) 
				k=k+nnarc 
			end do 
		end do 

		!     generate outer boundary node list
		n1=1 
		n2=(nnedge-1)*nnarc+1 
		n3=nn 
		n4=nnarc 
		onbn=0 
		do  i=n1,n2-nnarc,nnarc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n2,n3-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n3,n4+nnarc,-nnarc                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n4,n1+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
			call new_obnd_node(onbn,i) 
		end do 
		obn(0)=n1+1 
		!
		!     Make area 1 though may not be used
		call reallocate_boundary_arrays(1,onbn) 
		nbn(1)=onbn 
		do  j=0,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
			bn(1,j)=obn(j) 
		end do 
		!
		area=1 
		plan_view=.true. 
		call plot_defaults 
		call do_screen_plot 
		saved=.false. 
		have_grid=.true. 
		if (yesno(' Regenerate? ',1)) then 
			call IMouseCursorHide 
			call IGrAreaClear 
		else
			exit
		endif 
	end do

end subroutine wedge_gen                                                            
!----------------------------------------------------------------------
subroutine wedge_form 
    use gb 
   	implicit none

    external wedge_form_chk 
	integer :: kexit

    abort=.false. 

    !     initialize defaults
    if (.not. wedg_in_rpt) then 
        title(1)=' '
        i_radius=10.0 
        o_radius=100.0 
        arc=45.0 
        nnarc=11 
        nnedge=21 
    endif 
     
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,58,17) 
    call IFormLoad('w',formdir(:frmlen)//'wedg.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(501,i_radius,frmt(nfrmt_gen)) 
    call IFormPutReal(502,o_radius,frmt(nfrmt_gen)) 
    call IFormPutReal(503,arc,frmt(nfrmt_gen)) 
    call IFormPutInteger(505,nnedge) 
    call IFormPutInteger(507,nnarc) 
    call IFormPutString(506,title(1)) 
    call IFormShow 
    ifinit = 506 

    !     Allow the user to edit the form
	do
		call IFormEditUser(ifinit,ifexit,wedge_form_chk) 

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('wedge.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IFormGetReal(501,i_radius) 
			call IFormGetReal(502,o_radius) 
			call IFormGetReal(503,arc) 
			call IFormGetInteger(505,nnedge) 
			call IFormGetInteger(507,nnarc) 
			call IFormGetString(506,title(1)) 
			call IWinClose(1) 
			wedg_in_rpt=.true. 
			exit
		end select
	end do

end subroutine wedge_form                                                           
!----------------------------------------------------------------------
subroutine wedge_form_chk(ifield,iexitk) 
    use gb 
   	implicit none

	integer :: ifield,iexitk, nnarc_f, nnedge_f
    real ::  i_radius_f, o_radius_f, arc_f

    select case (ifield)
	case (501)  
        call IFormGetReal(501,i_radius_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,10.0,frmt(nfrmt_gen)) 
        else if(i_radius_f.lt.0.00001) then 
            call warn_wait('Inner radius too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.00001,frmt(nfrmt_gen)) 
        else if(i_radius_f.gt.val_max) then 
            call warn_wait('Inner radius too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetReal(501,i_radius_f) 
        call IFormGetReal(502,o_radius_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,100.0,frmt(nfrmt_gen)) 
        else if(o_radius_f.gt.val_max) then 
            call warn_wait('Outer radius too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(502,val_max,frmt(nfrmt_gen)) 
        endif 
    case (503) 
        call IFormGetReal(503,arc_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,0.0,frmt(nfrmt_gen)) 
        else if(arc_f.lt.1.0) then 
            call warn_wait('Arc < 1.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,1.0,frmt(nfrmt_gen)) 
        else if(arc_f.gt.90.0) then 
            call warn_wait('Arc > 90.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,90.0,frmt(nfrmt_gen)) 
        endif 
    case (505) 
        call IFormGetInteger(507,nnarc_f) 
        call IFormGetInteger(505,nnedge_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,11) 
        else if(nnedge_f.le.1) then 
            call warn_wait  & 
            ('NNEDGE <= 1 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutInteger(505,2) 
        endif 
    case (507) 
        call IFormGetInteger(505,nnedge_f) 
        call IFormGetInteger(507,nnarc_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=507 
            call IFormPutInteger(507,11) 
        else if(nnarc_f.le.1) then 
            call warn_wait  & 
            ('NNARC <= 1 ... will reset') 
            iexitk=0 
            ifield=507 
            call IFormPutInteger(507,2) 
        endif 
    end select 

    if(ifield.ne.501) then 
        call IFormGetReal(501,i_radius_f) 
        call IFormGetReal(502,o_radius_f) 
        if(o_radius_f.le.i_radius_f) then 
            call warn_wait('Outer radius <= inner radius') 
            iexitk=0 
            ifield=501 
            return 
        endif 
    endif 

end subroutine wedge_form_chk                                                       
!----------------------------------------------------------------------
subroutine import_ovr_file 
    use gb 
   	implicit none

	integer :: i
	real(dr) :: xovrmin, xovrmax, yovrmin, yovrmax

    abort=.false.
	call read_overlay 
    if(abort) return 
     
    xovrmin=1.e20 
    xovrmax=-1.e20 
    yovrmin=1.e20 
    yovrmax=-1.e20 
    do i=2,nnovr 
        if(abs(xo(i)-xo(1)).gt.1.e-5) then 
            if(xo(i).lt.xovrmin) xovrmin=xo(i) 
            if(xo(i).gt.xovrmax) xovrmax=xo(i) 
            if(yo(i).lt.yovrmin) yovrmin=yo(i) 
            if(yo(i).gt.yovrmax) yovrmax=yo(i) 
        endif 
    end do 
     
    nn=2 
     
    3     x(1)=xovrmin 
    x(2)=xovrmax 
    y(1)=yovrmin 
    y(2)=yovrmax 
     
    call plot_defaults 
    elength(:)=(gxmax-gxmin)/50. 
    y_elength(:)=(gymax-gymin)/50. 
    scr_ratio=elength(1)/y_elength(1) 
    close(8) 
    call IWinClose(1) 

end subroutine import_ovr_file                                                      
!----------------------------------------------------------------------
subroutine plot_current_overlay 
    use gb 
   	implicit none

	integer :: i

    call IGrColourN(ncol_ovr) 
    do  i=1,nnovr-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        if(abs(xo(i)-xo(1)).lt.1.e-5) then 
            call IGrMoveTo(sngl(xo(i+1)),sngl(yo(i+1))) 
        else 
            call IGrLineTo(sngl(xo(i)),sngl(yo(i))) 
        endif 
    end do 

end subroutine plot_current_overlay                                                 
!----------------------------------------------------------------------
subroutine layer_gen 
    use gb 
   	implicit none

    integer :: i, j, k, n, nset, nlyr, nny, nnx, nbound, start, nnc, se, ee, n1, n2, n3, n4
	real(dr) :: ybot, ytop, dy 
	integer, PARAMETER :: maxncp=50
	integer, PARAMETER :: maxnlyr=17

    COMMON /LAYR/ xset,yset,dx,nnlyr,nset,nlyr 
    INTEGER nnlyr(maxnlyr) 
    REAL xset(maxncp),yset(maxncp,maxnlyr+1),dx(maxncp-1) 
    real(dr) :: xcur, ycur 
     
    
    do
		call layer_input_form 
		if(abort) return 
     
		do  i=1,nset                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
			call cp_input_form(i) 
			if(abort) return 
		end do 
		ymin=1.0E+20 
		ymax=0.0 
		do   i=1,nset                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
			ymin=min(yset(i,1),ymin) 
			ymax=max(yset(i,nlyr+1),ymax) 
		end do 
		xmin=xset(1) 
		xmax=xset(nset) 
		call nnl_input_form 
		if(abort) return 
		nny=1 
		do  i=1,nlyr                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
			nny=nny+nnlyr(i)-1 
		end do 

		nnx=1 
		xcur=xset(1) 
		i=1 

		
		do 
			if(xcur.ge.xset(i+1)) then 
				i=i+1 
				xcur=xset(i) 
			endif 
			if(i.lt.nset) then 
				xcur=xcur+dx(i) 
				nnx=nnx+1 
			else
				exit 
			endif 
		end do

		! form problem arrays
		nn=nnx*nny 
		call reallocate_node_arrays(nn) 
     
		ne=(nnx-1)*(nny-1)*2 
		call reallocate_element_arrays(ne) 
     
		nbound=2*nnx+2*(nny-1) 
		nb=nny+1 

		! Node coordinate generation
		n=0 
		xcur=xset(1) 
		i=1 
    
		do
			if(xcur.ge.xset(i+1)) then 
				i=i+1 
				xcur=xset(i) 
			endif 
		
			do  j=1,nlyr                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
				if(i.lt.nset) then 
					ybot=yset(i,j)+(yset(i+1,j)-yset(i,j))  & 
					*(xcur-xset(i))/(xset(i+1)-xset(i)) 
					ytop=yset(i,j+1)+(yset(i+1,j+1)-yset(i,j+1))  & 
					*(xcur-xset(i))/(xset(i+1)-xset(i)) 
				else 
					ybot=yset(i,j) 
					ytop=yset(i,j+1) 
				endif 
				dy=(ytop-ybot)/(nnlyr(j)-1) 
				ycur=ybot 
				start=1 
				if(j.gt.1) then 
					ycur=ycur+dy 
					start=2 
				endif 
				do  k=start,nnlyr(j)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             
					call new_node(n,xcur,ycur) 
					ycur=ycur+dy 
				end do 
			end do 
			
			if (i.lt.nset) then 
				xcur=xcur+dx(i) 
			else
				exit 
			endif
		
		end do	 

		! generate element incidences
		n=0 
		do  j=1,nny-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
			nnc=j 
			do  i=1,nnx-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
				call add_element(n,nnc,nnc+nny,nnc+1,1) 
				call add_element(n,nnc+1,nnc+nny,nnc+nny+1,1) 
				nnc=nnc+nny 
			end do 
		end do 

		! initialize element areas
		se=1 
		do  i=1,nlyr                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
			ee=se+(nnlyr(i)-1)*(nnx-1)*2-1 
			do  j=se,ee                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                      
				el_area(j)=i 
			end do 
			se=ee+1 
		end do 

		!     generate outer boundary node list
		n1=1 
		n2=(nnx-1)*nny+1 
		n3=nn 
		n4=nny 
		onbn=0 
		do  i=n1,n2-nny,nny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n2,n3-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n3,n4+nny,-nny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n4,n1+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
			call new_obnd_node(onbn,i) 
		end do 
		obn(0)=n1+1 

		!     generate area boundary node connections
		if(nlyr.eq.1) then 
			call reallocate_boundary_arrays(1,onbn) 
			nbn(1)=onbn 
			do  j=0,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
				bn(1,j)=obn(j)  
			end do 
		else 
			call reallocate_boundary_arrays(nlyr,onbn) 
			n4=1 
			n3=(nnx-1)*nny+1 
			do  j=1,nlyr 
				n1=n4 
				n2=n3 
				n3=n2+nnlyr(j)-1 
				n4=n1+nnlyr(j)-1 
				nbn(j)=0 
				do i=n1+nny,n2,nny 
					call new_bnd_node(j,nbn(j),i)	 
				end do 
				do i=n2+1,n3 
					call new_bnd_node(j,nbn(j),i)	 
				end do 
				do i=n3-nny,n4,-nny 
					call new_bnd_node(j,nbn(j),i)	 
				end do 
				do i=n4-1,n1,-1 
					call new_bnd_node(j,nbn(j),i)	 
				end do 
				bn(j,0)=n1 
			end do 
		endif 

		area=nlyr 
		plan_view=.true. 
		call plot_defaults 
		call calc_bandwidth 
		have_grid=.true. 
		call IGrAreaClear 
		call do_screen_plot 
		saved=.false. 
		call InFlush 
		if (.not. yesno(' Regenerate? ',1)) then 
			exit 
		endif 
	end do

end subroutine layer_gen 
!----------------------------------------------------------------------
subroutine layer_input_form 
    use gb 
   	implicit none

	integer :: nset, nlyr, ifield, length, ndum, kexit

	integer, PARAMETER :: maxncp=50
	integer, PARAMETER :: maxnlyr=17

    COMMON /LAYR/ xset,yset,dx,nnlyr,nset,nlyr 
    INTEGER nnlyr(maxnlyr) 
    REAL xset(maxncp),yset(maxncp,maxnlyr+1),dx(maxncp-1) 

    !  set up and display default values
    if (.not. lyr_in_rpt) then 
        title(1)=' ' 
        nset=3 
        nlyr=2 
    endif 

    abort=.false. 
    call InPopup('ON') 
    call ITextColour(wht,blk) 
    call IWinOpen(1,1,78,7) 
    call IWinOutCentre(1,'LAYERED GRID GENERATION PARAMETERS') 
    call IWinOutStringXY(4,3,'Title : ') 
    call IWinOutStringXY(4,4,'Number of control points : ') 
    call IWinOutStringXY(4,5,'Number of layers         : ') 
    call IWinOutCentre(6,'Cursor up/down or return to move') 
    call IWinOutCentre(7,'Escape to exit, F1 for help') 
    !
    call IWinOutStringXY(12,3,title(1)) 
    call IWinOutIntegerXY(33,4,nset,3) 
    call IWinOutIntegerXY(33,5,nlyr,3) 
    ifield = 1 
    !      call keysel(1)

    !  get response from currently selected field in reverse video
	do 
		if (ifield.eq.1) then 
			call InStringXYDef(13,4,' ',0,title(1),length) 
			call IWinOutStringXY(12,3,title(1)) 
		else if (ifield.eq.2) then 
			ndum=nset 
			call InIntegerXYDef(34,5,' ',0,nset,3) 
			if(nset.le.1 .or. nset.gt.50) then 
				call range_error(  & 
				'Number of control points',  & 
				'must be greater than or equal to 2 and',  & 
				'less than or equal to 50') 
				nset=ndum 
				cycle 
			endif 
			call IWinOutIntegerXY(33,4,nset,3) 
		else if (ifield.eq.3) then 
			ndum=nlyr 
			call InIntegerXYDef(34,6,' ',0,nlyr,3) 
			if(nlyr.lt.1 .or. nlyr.gt.17) then 
				call range_error(  & 
				'Number of layers must be',  & 
				'must be greater than or equal to 1 and',  & 
				'less than or equal to 17') 
				nlyr=ndum 
				cycle 
			endif 
			call IWinOutIntegerXY(33,5,nlyr,3) 
		endif 

		!  which 'exit' key did the user press ?
		kexit = InfoInput(55)
		select case (kexit) 
		case (21)      
			ifield = mod(ifield,3) + 1 
		case (22)      
			call do_help('gen_lyr.hlp') 
		case (23)      
			exit 
		case (24)      
			ifield = mod(ifield,3) + 1 
		case (25)      
			ifield = ifield - 1 
			if (ifield.eq.0) ifield = 3 
		case (26)      
			abort=.true. 
			call IWinClose(1)
			return
		end select	 
    end do


    call IWinClose(1) 

end subroutine layer_input_form 
!----------------------------------------------------------------------
subroutine cp_input_form(nds) 
    use gb 
   	implicit none

	integer :: i, nds, nlyr, nset, ifield, kexit
	real(dr) :: dum


	integer, PARAMETER :: maxncp=50
	integer, PARAMETER :: maxnlyr=17

    COMMON /LAYR/ xset,yset,dx,nnlyr,nset,nlyr 
    INTEGER nnlyr(maxnlyr) 
    REAL xset(maxncp),yset(maxncp,maxnlyr+1),dx(maxncp-1) 
    character*3 str_nds,str_lyr 
    character*8 str_last 
     

    abort=.false. 
    !  set up and display default values
    if(.not. lyr_in_rpt) then 
        if (nds.eq.1) then 
            xset(1)=0.0 
            dx(1)=10.0 
            yset(1,1)=0.0 
            do  i=2,nlyr+1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
                yset(1,i)=yset(1,i-1)+1.0 
            end do 
        else 
            xset(nds)=xset(nds-1)+dx(nds-1) 
            dx(nds)=dx(nds-1) 
            do  i=1,nlyr+1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
                yset(nds,i)=yset(nds-1,i) 
            end do 
        endif 
    endif 
    call IntegerToString(nds,str_nds,'(i3)') 

    call InPopup('ON') 
    call ITextColour(wht,blk) 
    call IWinOpen(1,1,78,20) 
    call IWinOutCentre(1,'CONTROL POINT '//str_nds  & 
    //' PARAMETERS') 
    call IWinOutCentre(24,'Cursor up/down or return to move') 
    call IWinOutCentre(25,'Escape to exit, F1 for help') 
    call IWinOutStringXY(4,3,'X-coordinate of point        : ') 
    if(nds.lt.nset) call IWinOutStringXY  (4,4,'Element length to next point : ') 
    call IWinOutStringXY(4,5,'Base elevation               : ') 
    do  i=1,nlyr                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        call IntegerToString(i,str_lyr,'(i3)') 
        call IWinOutStringXY(4,i+5,'Top of layer'//str_lyr//' elevation    : ') 
    end do 
    !
    call IWinOutRealXY(35,3,xset(nds),frmt(nfrmt_gen)) 
    if(nds.lt.nset) call IWinOutRealXY(35,4,dx(nds),frmt(nfrmt_gen)) 
    call IWinOutRealXY(35,5,yset(nds,1),frmt(nfrmt_gen)) 
    do  i=2,nlyr+1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        call IWinOutRealXY(35,i+4,yset(nds,i),frmt(nfrmt_gen)) 
    end do 
    ifield = 1 

    !  get response from currently selected field in reverse video
    outer: do 
		if (ifield.eq.1) then 
			dum=xset(nds) 
			call InRealXYDef(36,4,' ',0,xset(nds),10,frmt(nfrmt_gen)) 
			if(nds.eq.1)then 
				if(xset(nds).lt.0.0) then 
					call range_error(  & 
					'X-coordinate of control point 1',  & 
					'must be greater than or equal to 0',  & 
					' ') 
					xset(nds)=dum 
					cycle
				endif 
			else 
				if(xset(nds).le.xset(nds-1)) then 
					call IRealToString(xset(nds-1),str_last,'(f9.2)') 
					call range_error(  & 
					'X-coordinate of this control point',  & 
					'must be greater than or equal to '//str_last,  & 
					' ') 
					xset(nds)=dum 
					cycle 
				endif 
			endif 
			call IWinOutRealXY(35,3,xset(nds),frmt(nfrmt_gen)) 
		else if (nds.lt.nset .and. ifield.eq.2) then 
			dum=dx(nds) 
			call InRealXYDef(36,5,' ',0,dx(nds),10,frmt(nfrmt_gen)) 
			if(dx(nds).le.0.0) then 
				call range_error(  & 
				'Node spacing to next control point',  & 
				'must be greater than 0',  & 
				' ') 
				dx(nds)=dum 
				cycle
			endif 
			call IWinOutRealXY(35,4,dx(nds),frmt(nfrmt_gen)) 
		else if (ifield.eq.3) then 
			dum=yset(nds,1) 
			call InRealXYDef(36,6,' ',0,yset(nds,1),10,frmt(nfrmt_gen)) 
			if(yset(nds,1).lt.0.0) then 
				call range_error(  & 
				'Elevation of base ',  & 
				'must be greater than or equal to 0',  & 
				' ') 
				yset(nds,1)=dum 
				cycle 
			endif 
			call IWinOutRealXY(35,5,yset(nds,1),frmt(nfrmt_gen)) 
		else if (ifield.gt.3) then 
			dum=yset(nds,ifield-2) 
			call InRealXYDef  & 
			(36,ifield+3,' ',0,yset(nds,ifield-2),10,frmt(nfrmt_gen)) 
			if(yset(nds,ifield-2).le.0.0) then 
				call range_error(  & 
				'Elevation of top of layer ',  & 
				'must be greater than 0',  & 
				' ') 
				yset(nds,ifield-2)=dum 
				cycle 
			endif 
			call IWinOutRealXY(35,ifield+2,yset(nds,ifield-2),  & 
			frmt(nfrmt_gen)) 
		endif 

		!  which 'exit' key did the user press ?
		kexit = InfoInput(55) 
		select case (kexit)    
		case (21)      
			ifield = mod(ifield,3+nlyr) + 1 
		case (22)      
			call do_help('cp_inpt.hlp') 
		case (23)
			exit
		case (24)      
			ifield = mod(ifield,3+nlyr) + 1 
		case (25)      
			ifield = ifield - 1 
			if (ifield.eq.0) ifield = 3+nlyr 
		case (26)      
			abort=.true. 
			call IWinClose(1)
			return
		end select	 
		
		do  i=2,nlyr+1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
			if(yset(nds,i).le.yset(nds,i-1)) then 
				call IRealToString(yset(nds,i-1),str_last,'(f8.1)') 
				call IntegerToString(i-1,str_lyr,'(i3)') 
				call range_error(  & 
				'Elevation of top of layer '//str_lyr,  & 
				'less than bottom ('//str_last//')',  & 
				' ') 
				ifield=i+2 
				cycle outer
			endif 
		end do 
	end do outer

    call IWinClose(1) 

end subroutine cp_input_form
!----------------------------------------------------------------------
subroutine nnl_input_form 
    use gb 
   	implicit none

	integer :: i, nlyr, ntot, ndum, ifield, kexit, nny, nnx, nset
	real:: xcur

	integer, PARAMETER :: maxncp=50
	integer, PARAMETER :: maxnlyr=17

    COMMON /LAYR/ xset,yset,dx,nnlyr,nset,nlyr 
    INTEGER nnlyr(maxnlyr) 
    REAL xset(maxncp),yset(maxncp,maxnlyr+1),dx(maxncp-1) 
    character*3 str_lyr 

    !  set up and display default values
    if(.not. lyr_in_rpt) then 
        do  i=1,nlyr                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
            nnlyr(i)=5 
        end do 
    endif 

    abort=.false. 
    call InPopup('ON') 
    call ITextColour(wht,blk) 
    call IWinOpen(1,1,78,20) 
    call IWinOutCentre(1,'VERTICAL NODE DEFINITION') 
    call IWinOutCentre(24,'Cursor up/down or return to move') 
    call IWinOutCentre(25,'Escape to exit, F1 for help') 
    do  i=1,nlyr                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        call IntegerToString(i,str_lyr,'(i3)') 
        call IWinOutStringXY(4,i+2,'Number of nodes across layer'//  & 
        str_lyr//' : ') 
    end do 
    call IWinOutStringXY(4,nlyr+3,'Total number of nodes vertically') 

    ntot=0 
    do  i=1,nlyr                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        ntot=ntot+nnlyr(i) 
        call IWinOutIntegerXY(40,i+2,nnlyr(i),3) 
    end do 
    ntot=ntot-nlyr+1 
    call IWinOutIntegerXY(40,nlyr+3,ntot,3) 
    ifield = 1 

    !  get response from currently selected field in reverse video
	do
    
		ndum=nnlyr(ifield) 
		ntot=ntot-nnlyr(ifield) 
		call InIntegerXYDef(41,ifield+3,' ',0,nnlyr(ifield),3) 
		if(nnlyr(ifield).le.1 .or. nnlyr(ifield).gt.999) then 
			call range_error(  & 
			'Number of nodes across layer',  & 
			'must be greater than or equal to 2 and',  & 
			'less than or equal to 999') 
			ntot=ntot+ndum 
			cycle
		endif 
		ntot=ntot+nnlyr(ifield) 
		call IWinOutIntegerXY(40,ifield+2,nnlyr(ifield),3) 
		call IWinOutIntegerXY(40,nlyr+3,ntot,3) 

		!  which 'exit' key did the user press ?
		kexit = InfoInput(55) 
		select case (kexit)
		case (21)
			ifield = mod(ifield,nlyr) + 1 
		case (22)
			call do_help('nnl_inp.hlp') 
		case (23)      
			exit 
		case (24)
		    ifield = mod(ifield,nlyr) + 1 
		case (25) 
		    ifield = ifield - 1 
			if (ifield.eq.0) ifield = nlyr 
		case (26)
			abort=.true. 
			call IWinClose(1) 
			return 
		end select
	end do

    nny=1 
    do  i=1,nlyr                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
        nny=nny+nnlyr(i)-1 
    end do 

    nnx=1 
    xcur=xset(1) 
	i=1 
    do
		if(xcur.ge.xset(i+1)) then 
			i=i+1 
			xcur=xset(i) 
		endif 
		if(i.lt.nset) then 
			xcur=xcur+dx(i) 
			nnx=nnx+1 
		else
			exit
		endif 
	end do

    lyr_in_rpt=.true. 
    call IWinClose(1) 

end subroutine nnl_input_form 

