 
!----------------------------------------------------------------------
subroutine plotedit_menu 
    use gb 
	implicit none

	integer :: iopt
	character(10) :: option_list(13)
	option_list=(/	'Size', &
					'Move mesh', &
					'Flags', &
					'Areas',  & 
					'X-axis', &
					'Y-axis', &
					'Title', &
					'Our_name', &
					'Date',  & 
					'Colours', &
					'Palette', &
					'General', &
					'White_BG' &
				/) 
     
    if(bg_flipped)option_list(13)='Black_BG' 

	iopt=1
	do
		call vmenu_general(option_list,13,itoolx,itooly,'Plot edit','plotedit.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call size_grid 
		case (2)   
			call move_all 
		case (3)   
			call flag_plot 
		case (4)   
			call flag_ab_menu 
		case (5)   
			call c_xax_form 
		case (6)   
			call c_yax_form 
		case (7)   
			call c_title_form 
		case (8)   
			call c_comp_form 
		case (9)   
			call c_date_form 
		case (10)   
			call colours_menu 
		case (11)   
			call def_palette 
		case (12)   
			call c_gp_form 
		case (13)   
			call flip_bg_col 
			if(bg_flipped) then 
				option_list(13)='Black_BG' 
			else 
				option_list(13)='White_BG' 
			endif 
			call do_screen_plot 
		endselect 
	end do

end subroutine plotedit_menu                                                        
!----------------------------------------------------------------------
subroutine flip_bg_col 
    use gb 
	implicit none

	integer :: nc

    bg_flipped=.not. bg_flipped 
    if(bg_flipped) then 
        nc=0 
    else 
        nc=223 
    endif 
    ncol_tit=nc 
    ncol_vec=nc 
    ncol_vecn=nc 
    ncol_xax=nc 
    ncol_xaxl=nc 
    ncol_yax=nc 
    ncol_yaxl=nc 
    ncol_cntr=nc 
    ncol_cbar=nc 
    ncol_fbar=nc 
    ncol_comp=nc 
    ncol_date=nc 
    ncol_ob=nc 
    ncol_ab=nc 
    ncol_fldn=nc 
    ncol_fldm=nc 
    ncol_fldv=nc 
    ncol_net1=nc 
    ncol_net2=nc 
    ncol_pname=nc 
    ncol_ename=nc 

end subroutine flip_bg_col                                                          
!----------------------------------------------------------------------
subroutine temp_title(i,new_title,old_title) 
    use gb 
	implicit none

	integer :: i

    character*(*) new_title 
    character*50 old_title 

    old_title=title(i) 
    title(i)=new_title 

end subroutine temp_title                                                           
!----------------------------------------------------------------------
subroutine flag_ab_menu 
    use gb 
	implicit none

	integer :: iopt
	character(10) :: option_list(2)
	option_list=(/	'All', &
					'Pick' &
				/) 

	iopt=1
	do
		call vmenu(option_list,2,itoolx,itooly,'Area flags','flagarea.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call all_areas_flag 
		case (2)  
			call tog_area_flag 
		endselect
	end do 

end subroutine flag_ab_menu                                                         
!----------------------------------------------------------------------
subroutine tog_area_flag 
    use gb 
	implicit none

	integer :: l
    logical :: right 
    real(dr) xm,ym 

    do
		abort=.false. 

		CALL mouse_show_read(xm,ym,right,'apick.mse') 
		if(right) return 

		call find_element(xm,ym,l) 
        if(l.gt.0) then 
            plot_area(el_area(l))=.not. plot_area(el_area(l)) 
            call do_screen_plot 
        endif 

	end do

end subroutine tog_area_flag                                                        
!----------------------------------------------------------------------
subroutine all_areas_flag 
    use gb 
	implicit none
     
    plot_area(:)=.true. 
    call do_screen_plot 

end subroutine all_areas_flag                                                       
!----------------------------------------------------------------------
subroutine move_net_menu 
    use gb 
	implicit none

	integer :: iopt
	character(10) :: option_list(3)
	option_list=(/	'All', &
					'First', &
					'Second' &
				/) 

	iopt=1
	do
		call vmenu(option_list,3,nwx,nwy,'Move net names','mv_net.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call move_net_names 
		case (2)  
			call move_first_name 
		case (3)  
			call move_second_name 
		endselect
	end do

end subroutine move_net_menu                                                        
!------------------------------------------------------------------------
subroutine colour_option 
    use gb 
	implicit none

    if(do_nprps) then 
        if(contours) then 
            if(do_ncolours .and. ncol_tot.gt.0) then 
                if(plt_drift) then 
                    call colcon_n_values(drift,cmin_d,cmax_d,cint_d) 
                else if(plt_stderr) then 
                    call colcon_n_values(stderr,cmin_s,cmax_s,cint_s) 
                else 
                    call colcon_n_values(nprop,cmin_n,cmax_n,cint_n) 
                endif 
            endif 
        else if(fills) then 
            call colfil_n_values 
        endif 
        if(do_pname) call plot_prop_name(cur_nprp_name) 
    endif 
    !
    if(do_eprps) then 
        if(contours) then 
            if(do_ecolours .and. ecol_tot.gt.0) then 
                call colcon_e_values(eprop,cmin_e,cmax_e,ecol_tot) 
            endif 
        else if(fills) then 
            call colfil_e_values 
        endif 
        if(do_pname) call plot_prop_name(cur_eprp_name) 
    endif 

end subroutine colour_option                                                        
!------------------------------------------------------------------------
subroutine colour_bar_option 
    use gb 
	implicit none

    if(do_nprps) then 
        if(contours) then 
            if(ncol_tot.gt.0 .and. do_ncolours) then 
                if(plt_drift) then 
                    call plot_cbar(cmin_d,cmax_d,cint_d,abs(ncol_tot)) 
                else if(plt_stderr) then 
                    call plot_cbar(cmin_s,cmax_s,cint_s,abs(ncol_tot)) 
                else 
                    call plot_cbar(cmin_n,cmax_n,cint_n,abs(ncol_tot)) 
                endif 
            else 
                if(plt_drift) then 
                    call plot_cline(cmin_d,cmax_d,cint_d,abs(ncol_tot)) 
                else if(plt_stderr) then 
                    call plot_cline(cmin_s,cmax_s,cint_s,abs(ncol_tot)) 
                else 
                    call plot_cline(cmin_n,cmax_n,cint_n,abs(ncol_tot)) 
                endif 
            endif 
             
        else if(fills) then 
            call plot_fbar(ncfill_tot) 
        endif 
    endif 

    if(do_eprps) then 
        if(contours) then 
            if(do_ecolours .and. ecol_tot.gt.0) then 
                if(plt_drift) then 
                    call plot_cbar(cmin_d,cmax_d,cint_d,abs(ecol_tot)) 
                else if(plt_stderr) then 
                    call plot_cbar(cmin_s,cmax_s,cint_s,abs(ecol_tot)) 
                else 
                    call plot_cbar(cmin_e,cmax_e,cint_e,abs(ecol_tot)) 
                endif 
            else 
                if(plt_drift) then 
                    call plot_cline(cmin_d,cmax_d,cint_d,abs(ecol_tot)) 
                else if(plt_stderr) then 
                    call plot_cline(cmin_s,cmax_s,cint_s,abs(ecol_tot)) 
                else 
                    call plot_cline(cmin_e,cmax_e,cint_e,abs(ecol_tot)) 
                endif 
                 
            endif 
        else if(fills) then 
            call plot_fbar(ecfill_tot) 
        endif 
    endif 

end subroutine colour_bar_option                                                    
!------------------------------------------------------------------------
subroutine contour_option 
    use gb 
	implicit none

    if(contours) then 
        if(do_nprps .and. do_ncontours) then 
            if(plt_drift) then 
                call contour_n_values(drift,cmin_d,cmax_d,cint_d) !,ncol_total)
            else if(plt_stderr) then 
                call contour_n_values(stderr,cmin_s,cmax_s,cint_s) !,ncol_tot)
            else 
                call contour_n_values(nprop,cmin_n,cmax_n,cint_n) !,ncol_tot)
            endif 
        endif 
        if(do_eprps .and. do_econtours) then 
            call contour_e_values(eprop,cmin_e,cmax_e,cint_e) 
        endif 
    endif 

end subroutine contour_option                                                       
!----------------------------------------------------------------------
subroutine hardcopy_menu 
    use gb 
	implicit none

	integer :: iopt
	character(10) :: option_list(3)
	option_list=(/	'Adjust', &
					'File', &
					'Plotter' &
				/) 
     
	iopt=1
	do
		call vmenu_general(option_list,3,itoolx,itooly,'Hardcopy','hardcopy.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call c_padj_form 
		case (2)  
			call plotter_plot(1) 
		case (3)  
			call plotter_plot(2) 
		endselect
	enddo

end subroutine hardcopy_menu                                                        
!----------------------------------------------------------------------
subroutine plot_grid 
    use gb 
	implicit none

	integer :: i

    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        call plot_element(i,ncol_el) 
    end do 

end subroutine plot_grid                                                            
!----------------------------------------------------------------------
subroutine plot_area_boundaries 
    use gb 
	implicit none

	integer :: i, j

    call igrcolourn(ncol_ab) 
    do  i=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        if(plot_area(i)) then 
            call igrmoveto(sngl(x(bn(i,0))),sngl(y(bn(i,0)))) 
            do  j=1,nbn(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
                call igrlineto(sngl(x(bn(i,j))),sngl(y(bn(i,j)))) 
            end do 
        endif 
    end do 

end subroutine plot_area_boundaries                                                 
!----------------------------------------------------------------------
subroutine plot_outer_boundary 
    use gb 
	implicit none

	integer :: i, j

    call igrcolourn(ncol_ob) 
    call igrmoveto(sngl(x(obn(0))),sngl(y(obn(0)))) 
    do  j=1,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        call igrlineto(sngl(x(obn(j))),sngl(y(obn(j)))) 
    end do 

    do  i=1,area                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        if(hole(i))then 
            call igrmoveto(sngl(x(bn(i,0))),sngl(y(bn(i,0)))) 
            do  j=1,nbn(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
                call igrlineto(sngl(x(bn(i,j))),sngl(y(bn(i,j)))) 
            end do 
        endif 
    end do 

end subroutine plot_outer_boundary                                                  
!----------------------------------------------------------------------
subroutine plot_title(i) 
    use gb 
	implicit none

	integer :: i, len

    call IGrColourN(ncol_tit) 
    call IGrCharJustify('C') 
    call IGrCharSize(cx*title_sz(i),cy*title_sz(i)) 
    len=IActualLength(title(i)) 
    if(len.ne.0) call IGrCharOut(xtit(i),ytit(i),title(i)(1:len)) 

end subroutine plot_title                                                           
!----------------------------------------------------------------------
subroutine plot_company_name 
    use gb 
	implicit none

    call IGrColourN(ncol_comp) 
    call IGrCharJustify('L') 
    call IGrCharSize(cx*comp_sz,cy*comp_sz) 
    call IGrCharOut(xcomp,ycomp,comp_name) 

end subroutine plot_company_name                                                    
!----------------------------------------------------------------------
subroutine plot_prop_name(prop_name) 
    use gb 
	implicit none

    integer :: len
	character(*) :: prop_name 

    call IGrColourN(ncol_pname) 
    call IGrCharJustify('C') 
    call IGrCharRotate(propl_ang) 
    len=max(1,IActualLength(prop_name)) 
    call IGrCharSize(cx*propl_sz,cy*propl_sz) 
    call IGrCharOut(xprop,yprop,prop_name(:len)) 
    call IGrCharRotate(0.0) 

end subroutine plot_prop_name                                                       
!----------------------------------------------------------------------
subroutine plot_date 
    use gb 
	implicit none

    call IGrColourN(ncol_date) 
    call IGrCharJustify('L') 
    call IGrCharSize(cx*date_sz,cy*date_sz) 
    call IGrCharOut(xdate,ydate,date) 

end subroutine plot_date                                                            
!------------------------------------------------------------------------
subroutine plabel(val,xp,yp,nfrmt,sz,ncol) 
    use gb 
	implicit none

    integer :: ncol, nfrmt, istrt, iend
	real :: sz, val, xp, yp
	character(20) :: fmt_str,label 

    call IGrCharSize(cx*sz,cy*sz) 
    call IGrColourN(ncol) 
    label=fmt_str(val,nfrmt) 
    call ILocateString(label,istrt,iend) 
    call IGrCharOut(xp,yp,' '//label(istrt:iend)//' ') 

end subroutine plabel                                                               
!----------------------------------------------------------------------
subroutine init_chosen 
    use gb 
	implicit none

	integer :: i

    !  Set all nodes and elements as chosen
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        call set(node(i),chosen) 
    end do 
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        call set(elem(i),chosen) 
    end do 

end subroutine init_chosen                                                          
!----------------------------------------------------------------------
subroutine plot_first_name 
    use gb 
	implicit none

	integer :: ncol2
	real :: sunit

    call IGrFillPattern(1,0,0) 
    sunit=(gxmax-gxmin)/100.0 
    call IGrColourN(ncol_net1) 
    call IGrMoveTo(xfirst,yfirst) 
    call IGrLineTo(xfirst+sunit*10.,yfirst) 
    call IGrColourN(ncol2) 
    call IGrCharSize(cx*flo_sz,cy*flo_sz) 
    call IGrCharOutRel('  '//cur_first_name) 

end subroutine plot_first_name                                                      
!----------------------------------------------------------------------
subroutine plot_second_name 
    use gb 
	implicit none

	integer :: ncol2
	real :: sunit

    call IGrFillPattern(1,0,0) 
    sunit=(gxmax-gxmin)/100.0 
    call IGrColourN(ncol_net2) 
    call IGrLineType(1) 
    call IGrMoveTo(xsecond,ysecond) 
    call IGrLineTo(xsecond+sunit*10.,ysecond) 
    call IGrLineType(0) 
    call IGrColourN(ncol2) 
    call IGrCharSize(cx*flo_sz,cy*flo_sz) 
    call IGrCharOutRel('  '//cur_second_name) 

end subroutine plot_second_name                                                     
!----------------------------------------------------------------------
subroutine flag_plot 
    use gb 
	implicit none

	integer :: kexit, iop

    character*20 flags(24) 
    data flags/	'  Outer boundary',  & 
				'  Area boundaries',  & 
				'  Elements',  & 
				'  Element numbers',  & 
				'  Shrink elements',  & 
				'  Nodes',  & 
				'  Node numbers',  & 
				'  Title',  & 
				'  Title line 2',  & 
				'  Title line 3',  & 
				'  X Axis',  & 
				'  X-axis label',  & 
				'  Y Axis',  & 
				'  Y-axis label',  & 
				'  Company name',  & 
				'  Date',  & 
				'  Field data markers',  & 
				'  Field data values',  & 
				'  Field data legend',  & 
				'  Vectors',  & 
				'  Overlays',  & 
				'  Segment numbers',  & 
				'  Reach & Hec2 ',  & 
				'  Hydrographs '/ 

    !     Set menu items as flagged if .true.
    call flag_menu_item(do_obnd,flags(1)) 
    call flag_menu_item(do_abnd,flags(2)) 
    call flag_menu_item(do_grid,flags(3)) 
    call flag_menu_item(do_elnm,flags(4)) 
    call flag_menu_item(do_elsh,flags(5)) 
    call flag_menu_item(do_node,flags(6)) 
    call flag_menu_item(do_ndnm,flags(7)) 
    call flag_menu_item(do_title(1),flags(8)) 
    call flag_menu_item(do_title(2),flags(9)) 
    call flag_menu_item(do_title(3),flags(10)) 
    call flag_menu_item(do_xaxis,flags(11)) 
    call flag_menu_item(do_xaxl,flags(12)) 
    call flag_menu_item(do_yaxis,flags(13)) 
    call flag_menu_item(do_yaxl,flags(14)) 
    call flag_menu_item(do_comp,flags(15)) 
    call flag_menu_item(do_date,flags(16)) 
    call flag_menu_item(do_fld_marker,flags(17)) 
    call flag_menu_item(do_fld_value,flags(18)) 
    call flag_menu_item(do_fld_legend,flags(19)) 
    call flag_menu_item(do_evectors,flags(20)) 
    call flag_menu_item(do_ovr,flags(21)) 
    call flag_menu_item(do_segnm,flags(22)) 
    call flag_menu_item(do_rch,flags(23)) 
    call flag_menu_item(do_hyd,flags(24)) 

    call InMultiple('*') 
    do
		call menu_laf 
		iop=IMenuVertic(flags,24,itoolx,itooly,'GENERAL PLOT FLAGS',0,2,1) 
		kexit=InfoInput(55) 
		select case (kexit)
		case (help)  
			call do_help('flag.mnu') 
			cycle
		case default
			exit	 
		end select 
	end do

    !     Clear all items
    do_obnd    =.false. 
    do_abnd    =.false. 
    do_grid    =.false. 
    do_elnm    =.false. 
    do_elsh    =.false. 
    do_node    =.false. 
    do_ndnm    =.false. 
    do_title(1)=.false. 
    do_title(2)=.false. 
    do_title(3)=.false. 
    do_xaxis   =.false. 
    do_xaxl    =.false. 
    do_yaxis   =.false. 
    do_yaxl    =.false. 
    do_comp    =.false. 
    do_date    =.false. 
    do_fld_marker   =.false. 
    do_fld_value   =.false. 
    do_fld_legend   =.false. 
    do_evectors=.false. 
    do_ovr=.false. 
    do_segnm   =.false. 
    do_rch   =.false. 
    do_hyd   =.false. 

    !     Set flagged items
    if(flags(1)(1:1).eq.'*') do_obnd    =.true. 
    if(flags(2)(1:1).eq.'*') do_abnd    =.true. 
    if(flags(3)(1:1).eq.'*') do_grid    =.true. 
    if(flags(4)(1:1).eq.'*') do_elnm    =.true. 
    if(flags(5)(1:1).eq.'*') do_elsh    =.true. 
    if(flags(6)(1:1).eq.'*') do_node    =.true. 
    if(flags(7)(1:1).eq.'*') do_ndnm    =.true. 
    if(flags(8)(1:1).eq.'*')do_title(1)=.true. 
    if(flags(9)(1:1).eq.'*')do_title(2)=.true. 
    if(flags(10)(1:1).eq.'*')do_title(3)=.true. 
    if(flags(11)(1:1).eq.'*')do_xaxis   =.true. 
    if(flags(12)(1:1).eq.'*')do_xaxl    =.true. 
    if(flags(13)(1:1).eq.'*')do_yaxis   =.true. 
    if(flags(14)(1:1).eq.'*')do_yaxl    =.true. 
    if(flags(15)(1:1).eq.'*')do_comp    =.true. 
    if(flags(16)(1:1).eq.'*')do_date    =.true. 
    if(flags(17)(1:1).eq.'*')do_fld_marker    =.true. 
    if(flags(18)(1:1).eq.'*')do_fld_value    =.true. 
    if(flags(19)(1:1).eq.'*')do_fld_legend    =.true. 
    if(flags(20)(1:1).eq.'*')do_evectors =.true. 
    if(flags(21)(1:1).eq.'*')do_ovr =.true. 
    if(flags(22)(1:1).eq.'*')do_segnm=.true. 
    if(flags(23)(1:1).eq.'*')do_rch=.true. 
    if(flags(24)(1:1).eq.'*')do_hyd=.true. 

    call InMultiple(' ') 
    !      call inctrl(34,0)
    call do_screen_plot 

end subroutine flag_plot                                                            
!----------------------------------------------------------------------
subroutine flag_menu_item(on,flag_name) 
    use gb 
	implicit none

    logical on 
    character*(*) flag_name 
    if (on) then 
        flag_name(1:1)='*' 
    endif 

end subroutine flag_menu_item                                                       
!----------------------------------------------------------------------
subroutine grid_limits 
    use gb 
	implicit none

	integer :: i

    xmin=1.e20 
    xmax=-1.e20 
    ymin=1.e20 
    ymax=-1.e20 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(x(i).lt.xmin) xmin=x(i) 
        if(x(i).gt.xmax) xmax=x(i) 
        if(y(i).lt.ymin) ymin=y(i) 
        if(y(i).gt.ymax) ymax=y(i) 
    end do 

end subroutine grid_limits                                                          
!----------------------------------------------------------------------
subroutine c_padj_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield, iexitk
	real :: padj_s_f, padj_h_f, padj_v_f

    select case (ifield)
	case (502) 
        call IFormGetReal(502,padj_s_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,1.0,frmt(nfrmt_gen)) 
        else if(padj_s_f.le.0.0) then 
            call warn_wait  & 
            ('Size factor <= 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(502,.01,frmt(nfrmt_gen)) 
        endif 
    case (503) 
        call IFormGetReal(503,padj_h_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,0.0,frmt(nfrmt_gen)) 
        else if(padj_h_f.lt.-8.5) then 
            call warn_wait  & 
            ('Horizontal shift  < -8.5 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,-8.5,frmt(nfrmt_gen)) 
        else if(padj_h_f.gt.8.0) then 
            call warn_wait  & 
            ('Horizontal shift  > 8.5 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,8.5,frmt(nfrmt_gen)) 
        endif 
    case (504) 
        call IFormGetReal(504,padj_v_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,0.0,frmt(nfrmt_gen)) 
        else if(padj_v_f.lt.-11.0) then 
            call warn_wait  & 
            ('Vertical shift  < -11.0 ... will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,-11.0,frmt(nfrmt_gen)) 
        else if(padj_v_f.gt.11.0) then 
            call warn_wait  & 
            ('Vertical shift  > 11.0 ... will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,11.0,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine c_padj_form_chk                                                      
!----------------------------------------------------------------------
subroutine c_title_form 
    use gb 
	implicit none

	integer :: i, ncol_old

    external c_title_form_chk 

	integer :: kexit
	integer, parameter  :: mv_t = 36
	integer, parameter  :: mv_t1 = 37
	integer, parameter  :: mv_t2 = 38
	integer, parameter  :: mv_t3 = 39

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    outer: do
		call IWinOpen(itoolx,itooly,54,27) 
		call IFormLoad('w',formdir(:frmlen)//'title.ifd',-1) 

		!     Display the form and set the initial default values and
		!     field to first one
		call IFormPutString(501,title(1)) 
		call iplt_set(iplt,do_title(1)) 
		call IFormPutMenu(502,yn,2,iplt) 
		call IFormPutReal(503,title_sz(1),frmt(nfrmt_gen)) 
		call IFormPutString(504,title(2)) 
		call iplt_set(iplt,do_title(2)) 
		call IFormPutMenu(505,yn,2,iplt) 
		call IFormPutReal(506,title_sz(2),frmt(nfrmt_gen)) 
		call IFormPutString(507,title(3)) 
		call iplt_set(iplt,do_title(3)) 
		call IFormPutMenu(508,yn,2,iplt) 
		call IFormPutReal(509,title_sz(3),frmt(nfrmt_gen)) 
		call IFormShow 
		ifinit = 501 

		!     Allow the user to edit the form
		do
			call IFormEditUser(ifinit,ifexit,c_title_form_chk)

			kexit=InfoInput(55)

			select case (kexit)
			case (help)
				call do_help('titles.edt')
				ifinit = ifexit
			case (escape)
				ifexit = 0
				abort=.true.
				call IWinClose(1)
				return

			case (mv_t, mv_t1, mv_t2, mv_t3)

				call IWinClose(1) 
				ncol_old=ncol_tit 
				ncol_tit=black 
				do  i=1,maxtitles                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
					if(do_title(i)) then 
						call IMouseCursorHide 
						call plot_title(i) 
					endif 
				end do 
				call IFormGetString(501,title(1)) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_title(1)) 
				call IFormGetReal(503,title_sz(1)) 
				call IFormGetString(504,title(2)) 
				call IFormGetMenu(505,iplt) 
				call flag_set(iplt,do_title(2)) 
				call IFormGetReal(506,title_sz(2)) 
				call IFormGetString(507,title(3)) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_title(3)) 
				call IFormGetReal(509,title_sz(3)) 
				ncol_tit=ncol_old 
				do  i=1,maxtitles                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
					if(do_title(i)) then 
						call IMouseCursorHide 
						call plot_title(i) 
					endif 
				end do 

				select case (kexit)
				case(mv_t) 
					call move_titles 
				
				case(mv_t1) 
					if(do_title(1)) call move_title(1) 
				
				case(mv_t2) 
					if(do_title(2)) call move_title(2) 
				
				case(mv_t3) 
					if(do_title(3)) call move_title(3) 
				
				end select 

				call IWinClose(1) 
				cycle outer 

			case default
				call IWinClose(1) 
				ncol_old=ncol_tit 
				ncol_tit=black 
				do  i=1,maxtitles                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
					if(do_title(i)) then 
						call IMouseCursorHide 
						call plot_title(i) 
					endif 
				end do 
				call IFormGetString(501,title(1)) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_title(1)) 
				call IFormGetReal(503,title_sz(1)) 
				call IFormGetString(504,title(2)) 
				call IFormGetMenu(505,iplt) 
				call flag_set(iplt,do_title(2)) 
				call IFormGetReal(506,title_sz(2)) 
				call IFormGetString(507,title(3)) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_title(3)) 
				call IFormGetReal(509,title_sz(3)) 
				ncol_tit=ncol_old 
				do  i=1,maxtitles                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
					if(do_title(i)) then 
						call IMouseCursorHide 
						call plot_title(i) 
					endif 
				end do 
				exit outer

			end select
		end do
	
	end do outer

end subroutine c_title_form                                                         
!----------------------------------------------------------------------
subroutine c_title_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: title_sz1, title_sz2, title_sz3

    select case (ifield)
	case (503)  
        call IFormGetReal(503,title_sz1) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,1.0,frmt(nfrmt_gen)) 
        else if(title_sz1.le.0.0) then 
            call warn_wait  & 
            ('Title line 1 size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,.1,frmt(nfrmt_gen)) 
        endif 
    case (506) 
        call IFormGetReal(506,title_sz2) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=506 
            call IFormPutReal(506,1.0,frmt(nfrmt_gen)) 
        else if(title_sz2.le.0.0) then 
            call warn_wait  & 
            ('Title line 2 size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=506 
            call IFormPutReal(506,.1,frmt(nfrmt_gen)) 
        endif 
        call IFormGetReal(509,title_sz3) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=509 
            call IFormPutReal(509,1.0,frmt(nfrmt_gen)) 
        else if(title_sz3.le.0.0) then 
            call warn_wait  & 
            ('Title line 3 size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=509 
            call IFormPutReal(509,.1,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine c_title_form_chk                                                     
!----------------------------------------------------------------------
subroutine c_comp_form 
    use gb 
	implicit none
    
	integer :: ncol_old
	integer :: kexit
	integer, parameter  :: mv_comp = 27

	external c_comp_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    outer: do
		call IWinOpen(itoolx,itooly,54,13) 
		call IFormLoad('w',formdir(:frmlen)//'company.ifd',-1) 

		!     Display the form and set the initial default values and
		!     field to first one
		call IFormPutString(501,comp_name) 
		call iplt_set(iplt,do_comp) 
		call IFormPutMenu(502,yn,2,iplt) 
		call IFormPutReal(503,comp_sz,frmt(nfrmt_gen)) 
		call IFormShow 
		ifinit = 501 

		!     Allow the user to edit the form
		do
			call IFormEditUser(ifinit,ifexit,c_comp_form_chk)

			kexit=InfoInput(55)

			select case (kexit)
			case (help)
				call do_help('company.edt')
				ifinit = ifexit
			case (escape)
				ifexit = 0
				abort=.true.
				call IWinClose(1)
				return
			case (mv_comp)
				call IWinClose(1) 
				ncol_old=ncol_comp 
				ncol_comp=black 
				if(do_comp) then 
					call IMouseCursorHide 
					call plot_company_name 
				endif 
				call IFormGetString(501,comp_name) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_comp) 
				call IFormGetReal(503,comp_sz) 
				ncol_comp=ncol_old 
				if(do_comp) then 
					call IMouseCursorHide 
					call plot_company_name 
				endif 
				if(do_comp) call move_company 
				call IWinClose(1) 
				cycle outer 
				
			case default
				call IWinClose(1) 
				ncol_old=ncol_comp 
				ncol_comp=black 
				if(do_comp) then 
					call IMouseCursorHide 
					call plot_company_name 
				endif 
				call IFormGetString(501,comp_name) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_comp) 
				call IFormGetReal(503,comp_sz) 
				ncol_comp=ncol_old 
				if(do_comp) then 
					call IMouseCursorHide 
					call plot_company_name 
				endif 

				exit outer
			end select
		end do

	end do outer

end subroutine c_comp_form                                                          
!----------------------------------------------------------------------
subroutine c_comp_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: comp_sz_f

    select case (ifield)
	case (503)  
        call IFormGetReal(503,comp_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,1.0,frmt(nfrmt_gen)) 
        else if(comp_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Company name size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,.1,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine c_comp_form_chk                                                      
!----------------------------------------------------------------------
subroutine c_date_form 
    use gb 
	implicit none

	integer :: ncol_old
	integer :: kexit
	integer, parameter  :: mv_date = 27
    external c_date_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    outer: do 
		call IWinOpen(itoolx,itooly,54,13) 
		call IFormLoad('w',formdir(:frmlen)//'date.ifd',-1) 

		!     Display the form and set the initial default values and
		!     field to first one
		call IFormPutString(501,date) 
		call iplt_set(iplt,do_date) 
		call IFormPutMenu(502,yn,2,iplt) 
		call IFormPutReal(503,date_sz,frmt(nfrmt_gen)) 
		call IFormShow 
		ifinit = 501 

        !     Allow the user to edit the form
        do
            call IFormEditUser(ifinit,ifexit,c_date_form_chk)

            kexit=InfoInput(55)

            select case (kexit)
            case (help)
                call do_help('date.edt')
                ifinit = ifexit
            case (escape)
                ifexit = 0
                abort=.true.
                call IWinClose(1)
                return
			case (mv_date)
				call IWinClose(1) 
				ncol_old=ncol_date 
				ncol_date=black 
				if(do_date) then 
					call IMouseCursorHide 
					call plot_date 
				endif 
				call IFormGetString(501,date) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_date) 
				call IFormGetReal(503,date_sz) 
				ncol_date=ncol_old 
				if(do_date) then 
					call IMouseCursorHide 
					call plot_date 
				endif 
				if(do_date) call move_date 
				call IWinClose(1) 
				cycle outer 

            case default
				call IWinClose(1) 
				ncol_old=ncol_date 
				ncol_date=black 
				if(do_date) then 
					call IMouseCursorHide 
					call plot_date 
				endif 
				call IFormGetString(501,date) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_date) 
				call IFormGetReal(503,date_sz) 
				ncol_date=ncol_old 
				if(do_date) then 
					call IMouseCursorHide 
					call plot_date 
				endif 
                exit outer
            end select
        end do
	end do outer

end subroutine c_date_form                                                          
!----------------------------------------------------------------------
subroutine c_date_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: date_sz_f

    select case (ifield)
	case (503) 
        call IFormGetReal(503,date_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,1.0,frmt(nfrmt_gen)) 
        else if(date_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Date size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,.1,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine c_date_form_chk                                                      
!----------------------------------------------------------------------
subroutine c_prop_form(nfrmt_prop,prop_name) 
    use gb 
	implicit none

	integer :: ncol_old
	integer :: nfrmt_prop
	integer :: kexit
	integer, parameter  :: mv_prop = 27
    external c_prop_form_chk 
    character*(*) prop_name 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    outer: do
		call IWinOpen(nwx,nwy,54,17) 
		call IFormLoad('w',formdir(:frmlen)//'propname.ifd',-1) 

		!     Display the form and set the initial default values and
		!     field to first one
		call IFormPutString(501,prop_name) 
		call iplt_set(iplt,do_pname) 
		call IFormPutMenu(502,yn,2,iplt) 
		call IFormPutReal(503,propl_sz,frmt(nfrmt_gen)) 
		call IFormPutReal(504,propl_ang,frmt(nfrmt_gen)) 
		call IFormPutMenu(506,frmt,11,nfrmt_prop) 
		call IFormPopUpMenu(506,11) 
		call IFormShow 
		ifinit = 501 

        !     Allow the user to edit the form
        do
            call IFormEditUser(ifinit,ifexit,c_prop_form_chk)

            kexit=InfoInput(55)

            select case (kexit)
            case (help)
                call do_help('property.edt')
                ifinit = ifexit
            case (escape)
                ifexit = 0
                abort=.true.
                call IWinClose(1)
                return
			case (mv_prop)
				call IWinClose(1) 
				ncol_old=ncol_pname 
				ncol_pname=black 
				if(do_pname) then 
					call IMouseCursorHide 
					call plot_prop_name(prop_name) 
				endif 
				call IFormGetString(501,prop_name) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_pname) 
				call IFormGetReal(503,propl_sz) 
				call IFormGetReal(504,propl_ang) 
				call IFormGetMenu(506,nfrmt_prop) 
				ncol_pname=ncol_old 
				if(do_pname) then 
					call IMouseCursorHide 
					call plot_prop_name(prop_name) 
				endif 
				if(do_pname) call move_prop_name(prop_name) 
				call IWinClose(1) 
				cycle outer 
            case default
				call IWinClose(1) 
				ncol_old=ncol_pname 
				ncol_pname=black 
				if(do_pname) then 
					call IMouseCursorHide 
					call plot_prop_name(prop_name) 
				endif 
				call IFormGetString(501,prop_name) 
				call IFormGetMenu(502,iplt) 
				call flag_set(iplt,do_pname) 
				call IFormGetReal(503,propl_sz) 
				call IFormGetReal(504,propl_ang) 
				call IFormGetMenu(506,nfrmt_prop) 
				ncol_pname=ncol_old 
				if(do_pname) then 
					call IMouseCursorHide 
					call plot_prop_name(prop_name) 
				endif 

                exit outer
            end select
        end do
	end do outer

end subroutine c_prop_form                                                          
!----------------------------------------------------------------------
subroutine c_prop_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: propl_sz_f, propl_ang_f

    select case (ifield)
	case (503) 
        call IFormGetReal(503,propl_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,1.0,frmt(nfrmt_gen)) 
        else if(propl_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Property name size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,.1,frmt(nfrmt_gen)) 
        endif 
    case (504) 
        call IFormGetReal(504,propl_ang_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,0.0,frmt(nfrmt_gen)) 
        else if(propl_ang_f.lt.0.0) then 
            call warn_wait  & 
            ('Property name angle < 0.0 ... will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,0.0,frmt(nfrmt_gen)) 
        else if(propl_ang_f.gt.360.0) then 
            call warn_wait  & 
            ('Property name angle > 360.0 ... will reset') 
            iexitk=0 
            ifield=504 
            call IFormPutReal(504,360.0,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine c_prop_form_chk                                                      
!----------------------------------------------------------------------
subroutine c_xax_form 
    use gb 
	implicit none

	integer :: ncol_old, ncol_oldl
	integer :: kexit

	integer, parameter :: mv_xax=36
	integer, parameter :: mv_xaxtl=37
	integer, parameter :: mv_xaxl=38



    external c_xax_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
	outer: do
		call IWinOpen(itoolx,itooly,54,25) 
		call IFormLoad('w',formdir(:frmlen)//'xaxis.ifd',-1) 

		!     Display the form and set the initial default values and
		!     field to first one
		call iplt_set(iplt,do_xaxis) 
		call IFormPutMenu(504,yn,2,iplt) 
		call IFormPutReal(501,xstart,frmt(nfrmt_gen)) 
		call IFormPutReal(502,xend,frmt(nfrmt_gen)) 
		call IFormPutReal(503,xinc,frmt(nfrmt_gen)) 
		call IFormPutReal(505,xaxtl_sz,frmt(nfrmt_gen)) 
		call IFormPutMenu(509,frmt,11,nfrmt_xaxtl) 
		call IFormPopUpMenu(509,11) 
		call iplt_set(iplt,do_xaxl) 
		call IFormPutMenu(508,yn,2,iplt) 
		call IFormPutReal(507,xaxl_sz,frmt(nfrmt_gen)) 
		call IFormPutString(506,xax_label) 
		call IFormShow 
		ifinit = 504 

        !     Allow the user to edit the form
        do
            call IFormEditUser(ifinit,ifexit,c_xax_form_chk)

            kexit=InfoInput(55)

            select case (kexit)
            case (help)
                call do_help('xaxis.edt')
                ifinit = ifexit
            case (escape)
                ifexit = 0
                abort=.true.
                call IWinClose(1)
                return

            case (mv_xax, mv_xaxtl, mv_xaxl)
				call IWinClose(1) 
				ncol_old=ncol_xax 
				ncol_xax=black 
				ncol_oldl=ncol_xaxl 
				ncol_xaxl=black 
				if(do_xaxis) then 
					call IMouseCursorHide 
					call plot_xax 
				endif 
				call IFormGetMenu(504,iplt) 
				call flag_set(iplt,do_xaxis) 
				call IFormGetReal(501,xstart) 
				call IFormGetReal(502,xend) 
				call IFormGetReal(503,xinc) 
				call IFormGetReal(505,xaxtl_sz) 
				call IFormGetMenu(509,nfrmt_xaxtl) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_xaxl) 
				call IFormGetReal(507,xaxl_sz) 
				call IFormGetString(506,xax_label) 
				ncol_xax=ncol_old 
				ncol_xaxl=ncol_oldl 
				if(do_xaxis) then 
					call IMouseCursorHide 
					call plot_xax 
				endif 
				select case (kexit)
		        case (mv_xax)
					if(do_xaxis) call move_xax 
		        case (mv_xaxtl)
					if(do_xaxis) call move_xaxtl 
		        case (mv_xaxl)
					if(do_xaxis .and. do_xaxl) call move_xaxl 
				end select  
				call IWinClose(1) 
				cycle outer

            case default
				call IWinClose(1) 
				ncol_old=ncol_xax 
				ncol_xax=black 
				ncol_oldl=ncol_xaxl 
				ncol_xaxl=black 
				if(do_xaxis) then 
					call IMouseCursorHide 
					call plot_xax 
				endif 
				call IFormGetMenu(504,iplt) 
				call flag_set(iplt,do_xaxis) 
				call IFormGetReal(501,xstart) 
				call IFormGetReal(502,xend) 
				call IFormGetReal(503,xinc) 
				call IFormGetReal(505,xaxtl_sz) 
				call IFormGetMenu(509,nfrmt_xaxtl) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_xaxl) 
				call IFormGetReal(507,xaxl_sz) 
				call IFormGetString(506,xax_label) 
				ncol_xax=ncol_old 
				ncol_xaxl=ncol_oldl 
				if(do_xaxis) then 
					call IMouseCursorHide 
					call plot_xax 
				endif 
                exit outer
            end select
        end do
	end do outer

end subroutine c_xax_form                                                           
!----------------------------------------------------------------------
subroutine c_xax_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: xstart_f, xend_f, xinc_f, xaxtl_sz_f, xaxl_sz_f

    select case (ifield)
	case (501) 
        call IFormGetReal(501,xstart_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutDouble(501,xmin,frmt(nfrmt_gen)) 
        else if(xstart_f.lt.val_min) then 
            call warn_wait('X axis start value too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_min,frmt(nfrmt_gen)) 
        else if(xstart_f.gt.val_max) then 
            call warn_wait('X axis start value too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetReal(501,xstart_f) 
        call IFormGetReal(502,xend_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutDouble(502,xmax,frmt(nfrmt_gen)) 
        else if(xend_f.gt.val_max) then 
            call warn_wait('X axis end value too big...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_max,frmt(nfrmt_gen)) 
        endif 
    case (503) 
        call IFormGetReal(501,xstart_f) 
        call IFormGetReal(502,xend_f) 
        call IFormGetReal(503,xinc_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,(xend_f-xstart_f)/10.0,frmt(nfrmt_gen)) 
        else if(xinc_f.le.0.0) then 
            call warn_wait('X increment < 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,(xend_f-xstart_f)/10.0,frmt(nfrmt_gen)) 
        else if(xinc_f.gt.val_max) then 
            call warn_wait('X increment too big ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    case (505) 
        call IFormGetReal(505,xaxtl_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,1.0,frmt(nfrmt_gen)) 
        else if(xaxtl_sz_f.le.0.0) then 
            call warn_wait  & 
            ('X axis tic label size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,.1,frmt(nfrmt_gen)) 
        endif 
    case (507) 
        call IFormGetReal(507,xaxl_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,1.0,frmt(nfrmt_gen)) 
        else if(xaxl_sz_f.le.0.0) then 
            call warn_wait  & 
            ('X axis label size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,.1,frmt(nfrmt_gen)) 
        endif 
    end select 

    if(ifield.ne.501) then 
        call IFormGetReal(501,xstart_f) 
        call IFormGetReal(502,xend_f) 
        if(xend_f.le.xstart_f) then 
            call warn_wait('X axis start value <= End value') 
            iexitk=0 
            ifield=501 
            return 
        endif 
    endif 

end subroutine c_xax_form_chk                                                       
!----------------------------------------------------------------------
subroutine move_xax 
    use gb 
	implicit none

    integer :: ncol_old, ncol_old2
	logical :: right 
    real(dr) xm,ym,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xstart+(xend-xstart)/2.0 
		ym=xax_y 
		call IMouseCursorXYG(xstart+(xend-xstart)/2.0,xax_y) 
		
		call rubber_line_vert(xm,ym,ym2,right,'nmove.mse') 
		if (right) return
        
		call IGrPlotMode('N') 
        ncol_old=ncol_xax 
        ncol_xax=black 
        ncol_old2=ncol_xaxl 
        ncol_xaxl=black 
        call plot_xax 
        xax_y=xax_y+(ym2-ym) 
        xaxl_y=xaxl_y+(ym2-ym) 
        xaxtl_y=xaxtl_y+(ym2-ym) 
        ncol_xax=ncol_old 
        ncol_xaxl=ncol_old2 
        call plot_xax 
        saved=.false. 

    end do 

end subroutine move_xax                                                             
!----------------------------------------------------------------------
subroutine move_xaxl 
    use gb 
	implicit none

    integer :: ncol_old, ncol_old2
    logical :: right 
    real(dr) xm,ym,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xaxl_x 
		ym=xaxl_y 
		call IMouseCursorXYG(xaxl_x,xaxl_y) 

		call rubber_line_vert(xm,ym,ym2,right,'nmove.mse') 
		if (right) return

        call IGrPlotMode('N') 
        ncol_old=ncol_xax 
        ncol_xax=black 
        ncol_old2=ncol_xaxl 
        ncol_xaxl=black 
        call plot_xax 
        xaxl_y=ym2 
        ncol_xax=ncol_old 
        ncol_xaxl=ncol_old2 
        call plot_xax 
        saved=.false. 

    end do 

end subroutine move_xaxl                                                            
!----------------------------------------------------------------------
subroutine move_xaxtl 
    use gb 
	implicit none

    integer :: ncol_old, ncol_old2
    logical :: right 
    real(dr) xm,ym,ym2 

    do
		call IGrCharSize(.4,.4) 
		xm=xstart 
		ym=xaxtl_y 
		call IMouseCursorXYG(xstart,xaxtl_y) 

		call rubber_line_vert(xm,ym,ym2,right,'nmove.mse') 
		if (right) return

        call IGrPlotMode('N') 
        ncol_old=ncol_xax 
        ncol_xax=black 
        ncol_old2=ncol_xaxl 
        ncol_xaxl=black 
        call plot_xax 
        xaxtl_y=ym2 
        ncol_xax=ncol_old 
        ncol_xaxl=ncol_old2 
        call plot_xax 
        saved=.false. 

    end do 

end subroutine move_xaxtl                                                           
!----------------------------------------------------------------------
subroutine plot_xax 
    use gb 
	implicit none

	integer :: istrt, iend
	real :: xcur

    character*20 fmt_str,label 

    call IGrColourN(ncol_xax) 
    call IGrCharJustify('C') 
    call IGrMoveTo(xstart,xax_y) 
    call IGrLineTo(xend,xax_y) 
    !
    call IGrCharSize(cx*xaxtl_sz,cy*xaxtl_sz) 

	do xcur=xstart,xend,xinc
		call IGrMoveTo(xcur,xax_y) 
		call IGrLineTo(xcur,xax_y-xtic) 
		label=fmt_str(xcur,nfrmt_xaxtl) 
		call ILocateString(label,istrt,iend) 
		call IGrCharOut(xcur,xaxtl_y,label(istrt:iend)) 
	end do

    call IGrMoveTo(xend,xax_y) 
    call IGrLineTo(xend,xax_y-xtic) 
    label=fmt_str(xend,nfrmt_xaxtl) 
    call ILocateString(label,istrt,iend) 
    call IGrCharOut(xend,xaxtl_y,label(istrt:iend)) 
    if (do_xaxis .and. do_xaxl) then 
        call IGrColourN(ncol_xaxl) 
        call IGrCharSize(cx*xaxl_sz,cy*xaxl_sz) 
        iend=max(1,IActualLength(xax_label)) 
        call IGrCharOut(xaxl_x,xaxl_y,xax_label(:iend)) 
    endif 

end subroutine plot_xax                                                             
!----------------------------------------------------------------------
subroutine c_yax_form 
    use gb 
	implicit none

	integer :: ncol_old, ncol_oldl
	integer :: kexit

	integer, parameter :: mv_yax=36
	integer, parameter :: mv_yaxtl=37
	integer, parameter :: mv_yaxl=38
    external c_yax_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    outer: do
		call IWinOpen(itoolx,itooly,54,25) 
		call IFormLoad('w',formdir(:frmlen)//'yaxis.ifd',-1) 

		!     Display the form and set the initial default values and
		!     field to first one
		call iplt_set(iplt,do_yaxis) 
		call IFormPutMenu(504,yn,2,iplt) 
		call IFormPutReal(501,ystart,frmt(nfrmt_gen)) 
		call IFormPutReal(502,yend,frmt(nfrmt_gen)) 
		call IFormPutReal(503,yinc,frmt(nfrmt_gen)) 
		call IFormPutReal(505,yaxtl_sz,frmt(nfrmt_gen)) 
		call IFormPutMenu(509,frmt,11,nfrmt_yaxtl) 
		call IFormPopUpMenu(509,11) 
		call iplt_set(iplt,do_yaxl) 
		call IFormPutMenu(508,yn,2,iplt) 
		call IFormPutReal(507,yaxl_sz,frmt(nfrmt_gen)) 
		call IFormPutString(506,yax_label) 
		call IFormShow 
		ifinit = 504 

        !     Allow the user to edit the form
        do
            call IFormEditUser(ifinit,ifexit,c_yax_form_chk)

            kexit=InfoInput(55)

            select case (kexit)
            case (help)
                call do_help('yaxis.edt')
                ifinit = ifexit
            case (escape)
                ifexit = 0
                abort=.true.
                call IWinClose(1)
                return

            case (mv_yax, mv_yaxtl, mv_yaxl)
				call IWinClose(1) 
				ncol_old=ncol_yax 
				ncol_yax=black 
				ncol_oldl=ncol_yaxl 
				ncol_yaxl=black 
				if(do_yaxis) then 
					call IMouseCursorHide 
					call plot_yax 
				endif 
				call IFormGetMenu(504,iplt) 
				call flag_set(iplt,do_yaxis) 
				call IFormGetReal(501,ystart) 
				call IFormGetReal(502,yend) 
				call IFormGetReal(503,yinc) 
				call IFormGetReal(505,yaxtl_sz) 
				call IFormGetMenu(509,nfrmt_yaxtl) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_yaxl) 
				call IFormGetReal(507,yaxl_sz) 
				call IFormGetString(506,yax_label) 
				ncol_yax=ncol_old 
				ncol_yaxl=ncol_oldl 
				if(do_yaxis) then 
					call IMouseCursorHide 
					call plot_yax 
				endif 

				select case (kexit)
		        case (mv_yax)
					if(do_yaxis) call move_yax 
		        case (mv_yaxtl)
					if(do_yaxis) call move_yaxtl 
		        case (mv_yaxl)
					if(do_yaxis .and. do_yaxl) call move_yaxl 
				end select  

				call IWinClose(1) 
				cycle outer

            case default
				call IWinClose(1) 
				ncol_old=ncol_yax 
				ncol_yax=black 
				ncol_oldl=ncol_yaxl 
				ncol_yaxl=black 
				if(do_yaxis) then 
					call IMouseCursorHide 
					call plot_yax 
				endif 
				call IFormGetMenu(504,iplt) 
				call flag_set(iplt,do_yaxis) 
				call IFormGetReal(501,ystart) 
				call IFormGetReal(502,yend) 
				call IFormGetReal(503,yinc) 
				call IFormGetReal(505,yaxtl_sz) 
				call IFormGetMenu(509,nfrmt_yaxtl) 
				call IFormGetMenu(508,iplt) 
				call flag_set(iplt,do_yaxl) 
				call IFormGetReal(507,yaxl_sz) 
				call IFormGetString(506,yax_label) 
				ncol_yax=ncol_old 
				ncol_yaxl=ncol_oldl 
				if(do_yaxis) then 
					call IMouseCursorHide 
					call plot_yax 
				endif 
                exit outer
            end select
        end do
    end do outer

end subroutine c_yax_form                                                           
!----------------------------------------------------------------------
subroutine c_yax_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
	real :: ystart_f, yend_f, yinc_f, yaxtl_sz_f, yaxl_sz_f

    select case (ifield)
	case (501) 
        call IFormGetReal(501,ystart_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutDouble(501,ymin,frmt(nfrmt_gen)) 
        else if(ystart_f.lt.val_min) then 
            call warn_wait('Y axis start value too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_min,frmt(nfrmt_gen)) 
        else if(ystart_f.gt.val_max) then 
            call warn_wait('Y axis start value too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetReal(501,ystart_f) 
        call IFormGetReal(502,yend_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutDouble(502,ymax,frmt(nfrmt_gen)) 
        else if(yend_f.gt.val_max) then 
            call warn_wait('Y axis end value too big...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutReal(502,val_max,frmt(nfrmt_gen)) 
        endif 
    case (503)
        call IFormGetReal(501,ystart_f) 
        call IFormGetReal(502,yend_f) 
        call IFormGetReal(503,yinc_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,(yend_f-ystart_f)/10.0,frmt(nfrmt_gen)) 
        else if(yinc_f.le.0.0) then 
            call warn_wait('Y increment < 0.0 ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,(yend_f-ystart_f)/10.0,frmt(nfrmt_gen)) 
        else if(yinc_f.gt.val_max) then 
            call warn_wait('Y increment too big ... will reset') 
            iexitk=0 
            ifield=503 
            call IFormPutReal(503,val_max,frmt(nfrmt_gen)) 
        endif 
    case (505) 
        call IFormGetReal(505,yaxtl_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,1.0,frmt(nfrmt_gen)) 
        else if(yaxtl_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Y axis tic label size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,.1,frmt(nfrmt_gen)) 
        endif 
    case (507) 
        call IFormGetReal(507,yaxl_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,1.0,frmt(nfrmt_gen)) 
        else if(yaxl_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Y axis label size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=507 
            call IFormPutReal(507,.1,frmt(nfrmt_gen)) 
        endif 
    end select
    !
    if(ifield.ne.501) then 
        call IFormGetReal(501,ystart_f) 
        call IFormGetReal(502,yend_f) 
        if(yend_f.le.ystart_f) then 
            call warn_wait('Y axis start value <= End value') 
            iexitk=0 
            ifield=501 
            return 
        endif 
    endif 

end subroutine c_yax_form_chk                                                       
!----------------------------------------------------------------------
subroutine move_yax 
    use gb 
	implicit none

    integer :: ncol_old, ncol_old2
    logical :: right 
    real(dr) xm,ym,xm2

    do
		call IGrCharSize(.4,.4) 
		xm=yax_x 
		ym=ystart+(yend-ystart)/2.0 
		call IMouseCursorXYG(yax_x,ystart+(yend-ystart)/2.0) 
		
		call rubber_line_horiz(xm,ym,xm2,right,'nmove.mse') 
		if (right) return 
        
		call IGrPlotMode('N') 
        ncol_old=ncol_yax 
        ncol_yax=black 
        ncol_old2=ncol_yaxl 
        ncol_yaxl=black 
        call plot_yax 
        yax_x=yax_x+(xm2-xm) 
        yaxl_x=yaxl_x+(xm2-xm) 
        yaxtl_x=yaxtl_x+(xm2-xm) 
        ncol_yax=ncol_old 
        ncol_yaxl=ncol_old2 
        call plot_yax 
        saved=.false. 
    
	end do 

end subroutine move_yax                                                             
!----------------------------------------------------------------------
subroutine move_yaxl 
    use gb 
	implicit none

    integer :: ncol_old, ncol_old2
    logical :: right 
    real(dr) xm,ym,xm2

    do
		call IGrCharSize(.4,.4) 
		xm=yaxl_x 
		ym=yaxl_y 
		call IMouseCursorXYG(yaxl_x,yaxl_y) 
		
		call rubber_line_horiz(xm,ym,xm2,right,'nmove.mse') 
		if (right) return
        
		call IGrPlotMode('N') 
        ncol_old=ncol_yax 
        ncol_yax=black 
        ncol_old2=ncol_yaxl 
        ncol_yaxl=black 
        call plot_yax 
        yaxl_x=xm2 
        ncol_yax=ncol_old 
        ncol_yaxl=ncol_old2 
        call plot_yax 
        saved=.false. 

    end do 

end subroutine move_yaxl                                                            
!----------------------------------------------------------------------
subroutine move_yaxtl 
    use gb 
	implicit none

    integer :: ncol_old, ncol_old2
    logical :: right 
    real(dr) xm,ym,xm2

    do
		call IGrCharSize(.4,.4) 
		xm=yaxtl_x 
		ym=ystart 
		call IMouseCursorXYG(yaxtl_x,ystart) 
		
		call rubber_line_horiz(xm,ym,xm2,right,'nmove.mse') 
		if (right) return 

        call IGrPlotMode('N') 
        ncol_old=ncol_yax 
        ncol_yax=black 
        ncol_old2=ncol_yaxl 
        ncol_yaxl=black 
        call plot_yax 
        yaxtl_x=xm2 
        ncol_yax=ncol_old 
        ncol_yaxl=ncol_old2 
        call plot_yax 
        saved=.false. 

    end do 

end subroutine move_yaxtl                                                           
!----------------------------------------------------------------------
subroutine plot_yax 
    use gb 
	implicit none

	integer :: istrt, iend
	real :: ycur
    character(20) :: fmt_str,label 

    call IGrColourN(ncol_yax) 
    call IGrCharJustify('R') 
    call IGrMoveTo(yax_x,ystart) 
    call IGrLineTo(yax_x,yend) 

    call IGrCharSize(cx*yaxtl_sz,cy*yaxtl_sz) 
    
	do ycur=ystart,yend,yinc
		call IGrMoveTo(yax_x,ycur) 
		call IGrLineTo(yax_x-ytic,ycur) 
		label=fmt_str(ycur,nfrmt_yaxtl) 
		call ILocateString(label,istrt,iend) 
		call IGrCharOut(yaxtl_x,ycur,label(istrt:iend)) 
	end do
    
	call IGrMoveTo(yax_x,yend) 
    call IGrLineTo(yax_x-ytic,yend) 
    label=fmt_str(yend,nfrmt_yaxtl) 
    call ILocateString(label,istrt,iend) 
    call IGrCharOut(yaxtl_x,yend,label(istrt:iend)) 
    call IGrCharJustify('C') 
    if(do_yaxis .and. do_yaxl) then 
        call IGrColourN(ncol_yaxl) 
        call IGrCharRotate(90.0) 
        iend=max(1,IActualLength(yax_label)) 
        call IGrCharSize(cx*yaxl_sz,cy*yaxl_sz) 
        call IGrCharOut(yaxl_x,yaxl_y,yax_label(:iend)) 
        call IGrCharRotate(0.0) 
    endif 
    call IGrCharDirection('H') 

end subroutine plot_yax                                                             
