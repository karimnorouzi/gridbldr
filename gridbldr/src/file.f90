!----------------------------------------------------------------------
subroutine file_menu 
    use gb 
	implicit none

	integer :: iopt
	character(17) :: option_list(4)
	option_list=(/	'Get .GRD', &
					'Save .GRD', &
					'Export', &
					'Import' &
				/) 
     
	iopt=1
	do
		call vmenu(option_list,4,nwx,nwy,'File','file.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			if(have_grid)then 
				call check_save 
				call set_up_local 
				call IMouseCursorHide 
				call IGrAreaClear 
				call gb_exit 
				call initialize_arrays 
			endif 
			call read_grid 
			if(abort) cycle 
			!
			call init_chosen 
			call screen_scale 
			call do_screen_plot 
			have_grid=.true. 
			exit 
		case(2) 
			if(have_grid) then 
				call save_grid 
			endif 
		case(3)  
			if(have_grid) then 
				call export_menu 
			endif 
		case(4) 
			call import_menu 
		end select
    end do 

end subroutine file_menu                                                            
!----------------------------------------------------------------------
subroutine import_menu 
    use gb 
	implicit none

	integer :: iopt
	character(12) :: option_list(2)
	option_list=(/	'Lists .IMP',  & 
					'GMS .2DM' &
				/) 

	iopt=1
	do
		call vmenu(option_list,2,nwx,nwy,'Import','import.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			if(have_grid)then 
				call check_save 
				call IGrAreaClear 
				call gb_exit 
				call initialize_arrays 
			endif 
			call import_imp_file 
			if(abort) cycle 
         
			call screen_scale 
			if(have_grid) then 
				call construct_ob 
				call init_chosen 
				call do_screen_plot 
			endif 
			call raw_grid 
			exit 
		case (2) 
			if(have_grid)then 
				call check_save 
				call IGrAreaClear 
				call gb_exit 
				call initialize_arrays 
			endif 
			call import_gms_2D_mesh 
			if(abort) cycle 
         
			call screen_scale 
			if(have_grid) then 
				call construct_ob 
				call init_chosen 
				call do_screen_plot 
			endif 
			call raw_grid 
			exit 
		end select
	end do

end subroutine import_menu                                                          
!----------------------------------------------------------------------
subroutine import_gms_2D_mesh 
    use gb 
	implicit none

    integer :: nel, i1, i2, i3, i4, e_area, nde 
    character(128) :: line 
    real(dr) :: xr,yr 
     
    ext='.2dm' 
    call get_oldfile 
    if(abort) return 
     
    open(8,file=cur_prefix(:flen)//'.2dm') 
    call message(' Reading file '//cur_prefix(:flen)//'.2dm...'//'please wait ') 
     
    nn=0 
    ne=0 
    !     If rectangles then split
    do 
        read(8,'(a)',iostat=status) line 
        if(status /= 0) exit 
         
        if(line(:3) == 'E3T') then ! triangle
            read(line(4:),*) nel,i1,i2,i3,e_area 
            40 format(5i8) 
            call add_element_no_plot(nel-1,i1,i2,i3,e_area) ! update node list of nel and increase array size if necessary
            if(nel > ne) ne=nel 
        else if(line(:3) == 'E4Q') then ! rectangle
            read(line(4:),*) nel,i1,i2,i3,i4,e_area 
            20 format(6i8) 
             
            ! split rectangle into 2 triangles
            call add_element_no_plot(nel*2-2,i1,i2,i4,e_area) ! update node list of nel and increase array size if necessary
            call add_element_no_plot(nel*2-1,i2,i3,i4,e_area) ! update node list of nel and increase array size if necessary
            if(nel*2 > ne) ne=nel*2 
			rect_mesh=.true.             
			paired_elements=.true.

        else if(line(:2) == 'ND') then ! node
            read(line(3:),*) nde,xr,yr   
            60 format(i8,2e15.8) 
            call new_node(nde-1,xr,yr) ! update x,y of nde and increase array size if necessary
            if(nde > nn) nn=nde 
        endif 
    end do 
     
    close(8) 
     
    call plot_defaults 
    call calc_bandwidth 
    have_grid=.true. 
    saved=.false. 

end subroutine import_gms_2D_mesh                                                   
!----------------------------------------------------------------------
subroutine import_all_ascii 
    use gb 
	implicit none

	integer :: i, j
     
    ext='.grd.ascii' 
    call get_oldfile 
    if(abort) return 
     
    call message(' Reading '//cur_prefix(:flen)//'...Please wait ') 
    open(8,file=cur_prefix(:flen)//'.grd.ascii',form='formatted') 
    5     format(a) 
    read(8,*) binary_switch 
    read(8,5) (title(i),i=1,3) 
    read(8,*) plan_view 
    read(8,*) nn 
    read(8,*) ne 
    read(8,*) nb 
    read(8,*) area 
    !
    read(8,*) xmin 
    read(8,*) xmax 
    read(8,*) ymin 
    read(8,*) ymax 
    read(8,*) gxmin 
    read(8,*) gxmax 
    read(8,*) gymin 
    read(8,*) gymax 
    read(8,*) sx 
    read(8,*) tx 
    read(8,*) sy 
    read(8,*) ty 
    read(8,*) cx 
    read(8,*) cy 
    read(8,*) accx 
    read(8,*) accy 
    !
    read(8,*) i_hcdrv 
    read(8,*) padj_s 
    read(8,*) padj_h 
    read(8,*) padj_v 
    read(8,*) i_orient 
    read(8,*) ncol_el 
    read(8,*) ncol_nd 
    read(8,*) ncol_ndnm 
    read(8,*) ncol_elnm 
    read(8,*) ncol_ovr 
    read(8,*) ncol_tit 
    read(8,*) ncol_vec 
    read(8,*) ncol_vecn 
    read(8,*) ncol_xax 
    read(8,*) ncol_xaxl 
    read(8,*) ncol_yax 
    read(8,*) ncol_yaxl 
    read(8,*) ncol_cntr 
    read(8,*) ncol_cbar 
    read(8,*) ncol_fbar 
    read(8,*) ncol_comp 
    read(8,*) ncol_date 
    read(8,*) ncol_ob 
    read(8,*) ncol_ab 
    read(8,*) ncol_fldn 
    read(8,*) ncol_fldm 
    read(8,*) ncol_fldv 
    read(8,*) ncol_net1 
    read(8,*) ncol_net2 
    read(8,*) ncol_pname 
    read(8,*) ncol_ename 
    read(8,*) ncol_segnm 

    read(8,*) xstart 
    read(8,*) xend 
    read(8,*) xinc 
    read(8,*) xax_y 
    read(8,*) xtic 
    read(8,*) xaxtl_y 
    read(8,*) xaxtl_sz 
    read(8,*) nfrmt_xaxtl 
    read(8,5) xax_label 
    read(8,*) xaxl_x 
    read(8,*) xaxl_y 
    read(8,*) xaxl_sz 

    read(8,*) ystart 
    read(8,*) yend 
    read(8,*) yinc 
    read(8,*) yax_x 
    read(8,*) ytic 
    read(8,*) yaxtl_x 
    read(8,*) yaxtl_sz 
    read(8,*) nfrmt_yaxtl 
    read(8,5) yax_label 
    read(8,*) yaxl_x 
    read(8,*) yaxl_y 
    read(8,*) yaxl_sz 

    read(8,*) (xtit(i),ytit(i),i=1,3) 
    read(8,*) (title_sz(i),i=1,3) 
    read(8,5) comp_name 
    read(8,*) xcomp,ycomp 
    read(8,*) comp_sz 
    read(8,*) xdate,ydate 
    read(8,*) date_sz 
    read(8,*) xfld,yfld 
    read(8,*) fld_marker_sz 
    read(8,*) fld_value_sz 
    !     read(8,*) fld_legend_sz !fred need to add but for compatibility with older grids leave as is for now
    read(8,*) nfrmt_fld 
    read(8,*) xvec,yvec 
    read(8,*) vecl_sz 
    read(8,*) nfrmt_evec 
    read(8,*) xfirst,yfirst 
    read(8,*) xsecond,ysecond 
    read(8,*) flo_sz 
    read(8,*) xprop,yprop 
    read(8,*) propl_sz 
    read(8,*) propl_ang 
    read(8,*) nfrmt_np 
    read(8,*) nfrmt_ep 

    read(8,*) xcbar_min 
    read(8,*) ycbar_min 
    read(8,*) xcbar_max 
    read(8,*) ycbar_max 
    read(8,*) cbartl_x 
    read(8,*) cbarl_sz 
    read(8,*) nfrmt_cbar 

    read(8,*) xfbar_min 
    read(8,*) yfbar_min 
    read(8,*) xfbar_max 
    read(8,*) yfbar_max 
    read(8,*) fbartl_x 
    read(8,*) fbarl_sz 
    read(8,*) nfrmt_fbar 

    read(8,*) nfrmt_ft 
    read(8,*) nfrmt_st 
    read(8,*) nfrmt_tt 
    read(8,*) bnl_sz 

    read(8,*) sn_sz 
    read(8,*) nfrmt_gen 

    read(8,*) do_obnd 
    read(8,*) do_abnd 
    read(8,*) do_grid 
    read(8,*) do_elnm 
    read(8,*) do_elsh 
    read(8,*) do_node 
    read(8,*) do_ndnm 
    read(8,*) (do_title(i),i=1,3) 
    read(8,*) do_xaxis 
    read(8,*) do_xaxl 
    read(8,*) do_yaxis 
    read(8,*) do_yaxl 
    read(8,*) do_date 
    read(8,*) do_comp 
    read(8,*) nwx 
    read(8,*) nwy 
    read(8,*) do_segnm 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.xyc.ascii',form='formatted') 
    read(8,*) nn 
    call reallocate_node_arrays(nn) 
    read(8,*) (x(i),y(i),i=1,nn) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.in3.ascii',form='formatted') 
    read(8,*) ne 
    call reallocate_element_arrays(ne) 
    read(8,*) (in(i,1),in(i,2),in(i,3),i=1,ne) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.seg.ascii',form='formatted') 
    read(8,*) nseg 
    call reallocate_segment_arrays(nseg) 
    read(8,*) (seg_node(i,1),seg_node(i,2),i=1,nseg) 
    read(8,*) (seg_el(i,1),seg_el(i,2),i=1,nseg) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.gbc.ascii',form='formatted') 
    do i=1,nn 
        read(8,*) node(i) 
    end do 
     
    do i=1,ne 
        read(8,*) elem(i) 
    enddo 
    do i=1,nseg 
        read(8,*) seg_is(i) 
    enddo 
    read(8,*) (bc_1(i),bc_2(i),bc_3(i),i=1,nn) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.ean.ascii',form='formatted') 
    read(8,*) (el_area(i),i=1,ne) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.bni.ascii',form='formatted') 
    read(8,*) onbn 
    call reallocate_outer_boundary_arrays(onbn) 
    read(8,*) (obn(i),i=0,onbn) 
    do i=1,area 
        read(8,*) hole(i) 
        read(8,*) plot_area(i) 
        read(8,*) nbn(i) 
        call reallocate_boundary_arrays(i,nbn(i)) 
        read(8,*) (bn(i,j),j=0,nbn(i)) 
        read(8,*) nbs(i) 
        read(8,*) (bs(i,j),j=0,nbs(i)) 
    end do 
    close(8) 

end subroutine import_all_ascii                                                     
!----------------------------------------------------------------------
subroutine read_grid 
    use gb 
	implicit none

	integer :: i, j
    
    ext='.grd' 
    call get_oldfile 
    if(abort) return 
     
    entry read_grid_batch 
     
    call message(' Reading '//cur_prefix(:flen)//'...Please wait ') 
    open(8,file=cur_prefix(:flen)//'.grd',form='formatted') 
    5     format(a) 
    read(8,*) binary_switch 
    read(8,5) (title(i),i=1,3) 
    read(8,*) plan_view 
    read(8,*) nn 
    read(8,*) ne 
    read(8,*) nb 
    read(8,*) area 

    read(8,*) xmin 
    read(8,*) xmax 
    read(8,*) ymin 
    read(8,*) ymax 
    read(8,*) gxmin 
    read(8,*) gxmax 
    read(8,*) gymin 
    read(8,*) gymax 
    read(8,*) sx 
    read(8,*) tx 
    read(8,*) sy 
    read(8,*) ty 
    read(8,*) cx 
    read(8,*) cy 
    read(8,*) accx 
    read(8,*) accy 

    read(8,*) i_hcdrv 
    read(8,*) padj_s 
    read(8,*) padj_h 
    read(8,*) padj_v 
    read(8,*) i_orient 
    read(8,*) ncol_el 
    read(8,*) ncol_nd 
    read(8,*) ncol_ndnm 
    read(8,*) ncol_elnm 
    read(8,*) ncol_ovr 
    read(8,*) ncol_tit 
    read(8,*) ncol_vec 
    read(8,*) ncol_vecn 
    read(8,*) ncol_xax 
    read(8,*) ncol_xaxl 
    read(8,*) ncol_yax 
    read(8,*) ncol_yaxl 
    read(8,*) ncol_cntr 
    read(8,*) ncol_cbar 
    read(8,*) ncol_fbar 
    read(8,*) ncol_comp 
    read(8,*) ncol_date 
    read(8,*) ncol_ob 
    read(8,*) ncol_ab 
    read(8,*) ncol_fldn 
    read(8,*) ncol_fldm 
    read(8,*) ncol_fldv 
    read(8,*) ncol_net1 
    read(8,*) ncol_net2 
    read(8,*) ncol_pname 
    read(8,*) ncol_ename 
    read(8,*) ncol_segnm 

    read(8,*) xstart 
    read(8,*) xend 
    read(8,*) xinc 
    read(8,*) xax_y 
    read(8,*) xtic 
    read(8,*) xaxtl_y 
    read(8,*) xaxtl_sz 
    read(8,*) nfrmt_xaxtl 
    read(8,5) xax_label 
    read(8,*) xaxl_x 
    read(8,*) xaxl_y 
    read(8,*) xaxl_sz 

    read(8,*) ystart 
    read(8,*) yend 
    read(8,*) yinc 
    read(8,*) yax_x 
    read(8,*) ytic 
    read(8,*) yaxtl_x 
    read(8,*) yaxtl_sz 
    read(8,*) nfrmt_yaxtl 
    read(8,5) yax_label 
    read(8,*) yaxl_x 
    read(8,*) yaxl_y 
    read(8,*) yaxl_sz 

    read(8,*) (xtit(i),ytit(i),i=1,3) 
    read(8,*) (title_sz(i),i=1,3) 
    read(8,5) comp_name 
    read(8,*) xcomp,ycomp 
    read(8,*) comp_sz 
    read(8,*) xdate,ydate 
    read(8,*) date_sz 
    read(8,*) xfld,yfld 
    read(8,*) fld_marker_sz 
    read(8,*) fld_value_sz 
    !     read(8,*) fld_legend_sz !fred need to add but for compatibility with older grids leave as is for now
    read(8,*) nfrmt_fld 
    read(8,*) xvec,yvec 
    read(8,*) vecl_sz 
    read(8,*) nfrmt_evec 
    read(8,*) xfirst,yfirst 
    read(8,*) xsecond,ysecond 
    read(8,*) flo_sz 
    read(8,*) xprop,yprop 
    read(8,*) propl_sz 
    read(8,*) propl_ang 
    read(8,*) nfrmt_np 
    read(8,*) nfrmt_ep 

    read(8,*) xcbar_min 
    read(8,*) ycbar_min 
    read(8,*) xcbar_max 
    read(8,*) ycbar_max 
    read(8,*) cbartl_x 
    read(8,*) cbarl_sz 
    read(8,*) nfrmt_cbar 

    read(8,*) xfbar_min 
    read(8,*) yfbar_min 
    read(8,*) xfbar_max 
    read(8,*) yfbar_max 
    read(8,*) fbartl_x 
    read(8,*) fbarl_sz 
    read(8,*) nfrmt_fbar 

    read(8,*) nfrmt_ft 
    read(8,*) nfrmt_st 
    read(8,*) nfrmt_tt 
    read(8,*) bnl_sz 

    read(8,*) sn_sz 
    read(8,*) nfrmt_gen 
    !
    read(8,*) do_obnd 
    read(8,*) do_abnd 
    read(8,*) do_grid 
    read(8,*) do_elnm 
    read(8,*) do_elsh 
    read(8,*) do_node 
    read(8,*) do_ndnm 
    read(8,*) (do_title(i),i=1,3) 
    read(8,*) do_xaxis 
    read(8,*) do_xaxl 
    read(8,*) do_yaxis 
    read(8,*) do_yaxl 
    read(8,*) do_date 
    read(8,*) do_comp 
    read(8,*) nwx 
    read(8,*) nwy 
    read(8,*) do_segnm 

	! For backwards compatibility, new variables below are assigned values if not present 
	! After revision 39
    read(8,*,iostat=status) rect_mesh
	if(status /= 0) then  ! assign all new variables 
		rect_mesh=.false.
		structured_numbering=.false.
		paired_elements=.false.
	else ! read rest of new variables
		read(8,*) structured_numbering
		read(8,*) paired_elements
		read(8,*) nx,ny
		read(8,*) number_y_first
		! Next revision ?? additions would go here
	endif

    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.xyc',form='unformatted') 
    read(8) nn 
    call reallocate_node_arrays(nn) 
    read(8) (x(i),y(i),i=1,nn) 
    close(8) 

  
    open(8,file=cur_prefix(:flen)//'.in3',form='unformatted') 
    read(8) ne 
    call reallocate_element_arrays(ne) 
    read(8) (in(i,1),in(i,2),in(i,3),i=1,ne) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.seg',form='unformatted') 
    read(8) nseg 
    call reallocate_segment_arrays(nseg) 
    read(8) (seg_node(i,1),seg_node(i,2),i=1,nseg) 
    read(8) (seg_el(i,1),seg_el(i,2),i=1,nseg) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.gbc',form='unformatted') 
    do i=1,nn 
        read(8) node(i) 
    end do 
    do i=1,ne 
        read(8) elem(i) 
    end do 
    do i=1,nseg 
        read(8) seg_is(i) 
    end do 
    read(8) (bc_1(i),bc_2(i),bc_3(i),i=1,nn) 
     
    open(8,file=cur_prefix(:flen)//'.ean',form='unformatted') 
    read(8) (el_area(i),i=1,ne) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.bni',form='unformatted') 
    read(8) onbn 
    call reallocate_outer_boundary_arrays(onbn) 
    read(8) (obn(i),i=0,onbn) 
    do i=1,area 
        read(8) hole(i) 
        read(8) plot_area(i) 
        read(8) nbn(i) 
        call reallocate_boundary_arrays(i,nbn(i)) 
        read(8) (bn(i,j),j=0,nbn(i)) 
        read(8) nbs(i) 
        read(8) (bs(i,j),j=0,nbs(i)) 
    end do 
    close(8) 
     
    if(novr.gt.0) then 
        call read_ovr_defaults 
    endif 
     
    if(i_hcdrv.eq.1) then 
        hce='hpg' 
        call IGrHardCopySelect(1,i_hcdrv) 
    else if(i_hcdrv.eq.2) then 
        hce='ps' 
        call IGrHardCopySelect(1,i_hcdrv) 
        call IGrHardCopyOptions(1,int(756*padj_s)) 
        call IGrHardCopyOptions(2,int(540*padj_s)) 
        call IGrHardCopyOptions(3,int(-20+72*padj_h)) 
        call IGrHardCopyOptions(4,int(-20+72*padj_v)) 
        call IGrHardCopyOptions(22,0) 
    else if(i_hcdrv.eq.6) then 
        hce='pcx' 
        call IGrHardCopySelect(1,i_hcdrv) 
        call IGrHardCopyOptions(1,int(756*padj_s)) 
        call IGrHardCopyOptions(2,int(540*padj_s)) 
        !        call ghcopt(1,800)
        !        call ghcopt(2,600)
        call IGrHardCopyOptions(23,8) 
    endif 
    if(i_orient.eq.1) then 
        call IGrHardCopyOptions(5,1) 
    else if(i_orient.eq.2) then 
        call IGrHardCopyOptions(5,0) 
    endif 

    call IWinClose(1) 

end subroutine read_grid                                                            
!----------------------------------------------------------------------
subroutine ob_2_dig 
    use gb 
	implicit none

	integer :: i
     
    ofile=cur_prefix(:flen)//'_ob.dig' 
    open(98,file=ofile,status='unknown', form='formatted') 
     
    write(98,*) 'Outer boundary from '//cur_prefix(:flen) 
    write(98,*) plan_view 
    write(98,*) '-999. -999.' 
    do i=1,onbn 
        nd=obn(i) 
        write(98,*) x(nd),y(nd) 
    end do 
    write(98,*) '-999. -999.' 
    close(98) 

end subroutine ob_2_dig                                                             
!----------------------------------------------------------------------
subroutine ob_2_olist 
    use gb 
	implicit none

	integer :: i
     
    ofile=cur_prefix(:flen)//'_ob.ordered_node_list' 
    open(98,file=ofile,status='unknown', form='formatted') 
     
    write(98,*) '! Outer boundary from '//cur_prefix(:flen) 
    do i=1,onbn 
        nd=obn(i) 
        write(98,*) nd 
    end do 
    close(98) 

end subroutine ob_2_olist                                                             
!----------------------------------------------------------------------
subroutine check_alloc(ialloc,string) 
	implicit none

	integer :: ialloc
    character(*) :: string 
     
    if(ialloc.ne.0) then 
        call mess_wait('ERROR: Allocating '//string)		 
        write(*,*) 'ERROR: Allocating ' 
        WRITE(*,*) string 
        stop 
    endif 
     
    return 
end subroutine check_alloc                                                          
!----------------------------------------------------------------------
subroutine get_oldfile 
    use gb 
	implicit none

    integer :: i, numfil, numdir, nstart_dir
	integer :: ifile, kexit
	character*50 dummy 
    character*50 names(2*maxfil) 
    integer pos 

    !     get current directory, list of subdirectories and filenames which
    !     match wildcard ext
    do
		call IOsDirName(curdir) 
     
		numfil=maxfil 
		call IOsDirEntryType('F') 
		call IOsDirList(' ','*'//ext,filnam,numfil) 
		numdir=maxfil 
		call IOsDirEntryType('D') 
		call IOsDirList(' ',' ',dirnam,numdir) 
     
		do i=1,numfil 
			names(i)=filnam(i) 
		enddo 
		names(numfil+1)='---- SUBDIRECTORIES ----' 
		nstart_dir=1 
		if(infoopsystem(1).eq.4) then 
			if(infoopsystem(9).eq.0) then 
				nstart_dir=nstart_dir+1 
				names(numfil+1+1)='..' 
			endif 
		endif 
		do i=1,numdir 
			names(numfil+nstart_dir+i)=dirnam(i) 
		enddo 
     
		abort=.false.
		
		do  
			call menu_laf 
			call InPopup('on') 
			ifile=IMenuScroll(names,numfil+numdir+nstart_dir,nwx,nwy,curdir,20,2,1) 
			kexit=InfoInput(55) 
			select case (kexit)
			
			case (help) 
				call do_help('get_ofil.mnu') 

			case (escape) 
				abort=.true. 
				return

			case default
				exit 
							 
			end select 
		
		end do
     
		if(ifile.le.numfil) then 
			dummy=filnam(ifile) 
			call Ilowercase(dummy) 
			pos=index(dummy,ext)-1 
			cur_prefix=dummy(:pos) 
			call Ilowercase(cur_prefix) 
			flen=IActualLength(cur_prefix) 
			exit
		else 
			call IOsDirChange(names(ifile)) 
		endif 
	end do

end subroutine get_oldfile                                                          
!----------------------------------------------------------------------
subroutine new_directory 
    use gb 
	implicit none

    integer :: i, numdir
	integer :: ifile, kexit
	character*50 names(2*maxfil) 
    character*50 entdir 

    !     get current directory, list of subdirectories and filenames
    call IOsDirName(curdir) 
    entdir=curdir 
    
	do 
		numdir=maxfil 
		call IOsDirEntryType('D') 
		call IOsDirList(' ',' ',dirnam,numdir) 
     
		do i=1,numdir 
			names(i)=dirnam(i) 
		enddo 
     
		abort=.false. 

		do 
			call menu_laf 
			call InPopup('on') 
			ifile=IMenuScroll(names,numdir,nwx,nwy,curdir,20,2,1) 
			kexit=InfoInput(55) 
			select case (kexit)
			case(help) 
				call do_help('new_dir.mnu') 

			case (escape) 
				abort=.true. 
				call IOsDirChange(entdir) 
				call IOsDirName(curdir) 
				return 
            
			case default
				call IOsDirChange(names(ifile)) 
				call IOsDirName(curdir) 
				if(ifile.le.1) return 
				exit

			end select
		end do
     
	
	end do

end subroutine new_directory                                                        
!----------------------------------------------------------------------
subroutine change_drive 
    use gb 
	implicit none

    integer :: i, ndrv, ierror, idrv, idrv_old
	character(10) :: drive_list(26) 
	character(3) :: testdir
    character*1 :: ds 
    
    ds=char(InfoOpSystem(6)) 

	call message(' Determining available drives...Please wait ') 

	ndrv=0
	do i=65,90
        testdir=char(i)//':'//ds 
		call IOsDirChange(testdir) 
		ierror=infoerror(1)
		if(ierror == 0) then
			ndrv=ndrv+1
			drive_list(ndrv)=testdir 
		end if
    end do 

	call IWinClose(1)

    idrv_old=idrv 
	call scrl_menu(drive_list,ndrv,itoolx, itooly,'Drives','drive.rd',idrv) 
	select case (idrv)
    case (scr_menu_escape)  ! user escaped from menu
		idrv=idrv_old 
	case default
		call IOsDirChange(drive_list(idrv)(:3)) 
    end select

    
end subroutine change_drive                                                        
!----------------------------------------------------------------------
subroutine export_menu 
    use gb 
	implicit none

	integer :: iopt
	character(25) :: option_list(5)
	option_list=(/	'GMS mesh .2DM',  & 
					'Tecplot',  & 
					'OB as .DIG file',  & 
					'OB ordered node list',  & 
					'All to ASCII format'  & 
				/) 

	iopt=1
	do
		call vmenu(option_list,5,nwx,nwy,'Export','export.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			if(.not. rect_mesh) then
				call write_2D_mesh_to_gms 
			else
				call write_2D_mesh_to_gms_quads 
			endif
		case (2) 
			if(.not. rect_mesh) then
				call write_2D_mesh_to_tecplot 
			else
				call write_2D_mesh_to_tecplot_quads 
			endif
		case (3) 
			call ob_2_dig 
		case (4) 
			call ob_2_olist
		case (5) 
			if(flen.ne.0) call export_all_ascii 
		endselect 
	end do

end subroutine export_menu                                                          
!----------------------------------------------------------------------
subroutine export_all_ascii 
    use gb 
	implicit none

	integer :: i, j
	logical :: contours_temp, fills_temp

    call message(' Converting '//cur_prefix(:flen)// ' to ASCII...Please wait ') 
    open(8,file=cur_prefix(:flen)//'.ascii_grd',form='formatted') 
    5     format(a) 
    write(8,*) binary_switch,' ! binary/ascii mode'
    write(8,5) (title(i),i=1,3) 
    write(8,*) plan_view,' ! plan-view/cross-section'
    write(8,*) nn,' ! number of nodes '
    write(8,*) ne,' ! number of elements '
    write(8,*) nb,' ! bandwidth '
    write(8,*) area,' ! number of areas '

    write(8,*) xmin,' ! grid x minimum'
    write(8,*) xmax,' ! grid x maximum'
    write(8,*) ymin,' ! grid y minimum'
    write(8,*) ymax,' ! grid x maximum'
    if(zoomed) then 
        write(8,*) o_gxmin,' ! screen x minimum'
        write(8,*) o_gxmax,' ! screen x maximum'
        write(8,*) o_gymin,' ! screen y minimum'
        write(8,*) o_gymax,' ! screen x maximum'
    else 
        write(8,*) gxmin,' ! screen x minimum'
        write(8,*) gxmax,' ! screen x maximum'
        write(8,*) gymin,' ! screen y minimum'
        write(8,*) gymax,' ! screen x maximum'
    endif 
    write(8,*) sx,' ! screen-user x-scale'
    write(8,*) tx,' ! screen-user x-translate'
    write(8,*) sy,' ! screen-user y-scale'
    write(8,*) ty,' ! screen-user y-translate'
    write(8,*) cx,' ! character size in x'
    write(8,*) cy,' ! character size in y'
    write(8,*) accx,' ! mouse precision in x'
    write(8,*) accy,' ! mouse precision in y'
    write(8,*) i_hcdrv,' ! hardcopy driver'
    write(8,*) padj_s,' ! plotted output scale'
    write(8,*) padj_h,' ! plotted output horizontal shift'
    write(8,*) padj_v,' ! plotted output vertical shift'
    write(8,*) i_orient,' ! hardcopy orientation'

    write(8,*) ncol_el,' Element colour number ' 
    write(8,*) ncol_nd,' Node colour number ' 
    write(8,*) ncol_ndnm,' Node number colour number ' 
    write(8,*) ncol_elnm,' Element number colour number ' 
    write(8,*) ncol_ovr,' Overlay colour number ' 
    write(8,*) ncol_tit,' Title colour number ' 
    write(8,*) ncol_vec,' Vector colour number ' 
    write(8,*) ncol_vecn,' Vector name colour number ' 
    write(8,*) ncol_xax,' Xaxis colour number ' 
    write(8,*) ncol_xaxl,' Xaxis label colour number ' 
    write(8,*) ncol_yax,' Yaxis colour number ' 
    write(8,*) ncol_yaxl,' Yaxis label colour number ' 
    write(8,*) ncol_cntr,' Contour colour number ' 
    write(8,*) ncol_cbar,' Colour bar colour number ' 
    write(8,*) ncol_fbar,' Fill bar colour number ' 
    write(8,*) ncol_comp,' Company name colour number ' 
    write(8,*) ncol_date,' Date colour number ' 
    write(8,*) ncol_ob,' Outer boundary colour number ' 
    write(8,*) ncol_ab,' Area boundary colour number ' 
    write(8,*) ncol_fldn,' Field name colour number ' 
    write(8,*) ncol_fldm,' Field marker colour number ' 
    write(8,*) ncol_fldv,' Field values colour number ' 
    write(8,*) ncol_net1,' Net first colour number ' 
    write(8,*) ncol_net2,' Net second colour number ' 
    write(8,*) ncol_pname,' Element property colour number ' 
    write(8,*) ncol_ename,' Element property colour number ' 
    write(8,*) ncol_segnm,' Segment number colour number ' 

    if(zoomed) then 
        write(8,*) o_xstart   ,' ! x-axis start'
        write(8,*) o_xend     ,' ! x-axis end'
        write(8,*) o_xinc     ,' ! x-axis increment'
        write(8,*) o_xax_y    ,' ! x-axis y-placement'
        write(8,*) o_xtic     ,' ! x-axis tic length'
        write(8,*) o_xaxtl_y  ,' ! x-axis tic label y-placement'
        write(8,*) o_xaxtl_sz ,' ! x-axis tic label size'
    else 
        write(8,*) xstart   ,' ! x-axis start'
        write(8,*) xend     ,' ! x-axis end'
        write(8,*) xinc     ,' ! x-axis increment'
        write(8,*) xax_y    ,' ! x-axis y-placement'
        write(8,*) xtic     ,' ! x-axis tic length'
        write(8,*) xaxtl_y  ,' ! x-axis tic label y-placement'
        write(8,*) xaxtl_sz ,' ! x-axis tic label size'
    endif 
    write(8,*) nfrmt_xaxtl 
    write(8,5) xax_label 
    if(zoomed) then 
        write(8,*) o_xaxl_x   ,' ! x-axis label x-placement'
        write(8,*) o_xaxl_y   ,' ! x-axis label y-placement'
    else 
        write(8,*) xaxl_x   ,' ! x-axis label x-placement'
        write(8,*) xaxl_y   ,' ! x-axis label y-placement'
    endif 
    write(8,*) xaxl_sz  ,' ! x-axis label size'

    if(zoomed) then 
        write(8,*) o_ystart,' ! y-axis start'
        write(8,*) o_yend  ,' ! y-axis end'
        write(8,*) o_yinc  ,' ! y-axis increment'
        write(8,*) o_yax_x ,' ! y-axis x-placement'
        write(8,*) o_ytic     ,' ! y-axis tic length'
        write(8,*) o_yaxtl_x  ,' ! y-axis tic label x-placement'
        write(8,*) o_yaxtl_sz ,' ! y-axis tic label size'
    else 
        write(8,*) ystart,' ! y-axis start'
        write(8,*) yend  ,' ! y-axis end'
        write(8,*) yinc  ,' ! y-axis increment'
        write(8,*) yax_x ,' ! y-axis x-placement'
        write(8,*) ytic     ,' ! y-axis tic length'
        write(8,*) yaxtl_x  ,' ! y-axis tic label x-placement'
        write(8,*) yaxtl_sz ,' ! y-axis tic label size'
    endif 
    write(8,*) nfrmt_yaxtl 
    write(8,5) yax_label 
    if(zoomed) then 
        write(8,*) o_yaxl_x   ,' ! y-axis label x-placement'
        write(8,*) o_yaxl_y   ,' ! y-axis label y-placement'
    else 
        write(8,*) yaxl_x   ,' ! y-axis label x-placement'
        write(8,*) yaxl_y   ,' ! y-axis label y-placement'
    endif 
    write(8,*) yaxl_sz  ,' ! y-axis label size'

    write(8,*) (xtit(i),ytit(i),i=1,3),' ! x,y  titles'
    write(8,*) (title_sz(i),i=1,3),' ! x,y  title sizes'
    write(8,5) comp_name 
    write(8,*) xcomp,ycomp,' ! company name placement'
    write(8,*) comp_sz,' ! company name size'
    write(8,*) xdate,ydate,' ! date placement'
    write(8,*) date_sz,' ! date size'
    write(8,*) xfld,yfld,' ! field name placement'
    write(8,*) fld_marker_sz,' ! field marker size'
    write(8,*) fld_value_sz,' ! field data value size'
    ! fred need to add fld_legend_sz but for compatibility with older grids leave as is for now
    write(8,*) nfrmt_fld 
    write(8,*) xvec,yvec,' ! vector name placement'
    write(8,*) vecl_sz,' ! vector name size'
    write(8,*) nfrmt_evec 
    write(8,*) xfirst,yfirst,' ! net 1 name placement'
    write(8,*) xsecond,ysecond,' ! net 2 name placement'
    write(8,*) flo_sz,' ! net name size'
    write(8,*) xprop,yprop,' ! property name placement'
    write(8,*) propl_sz,' ! property name size'
    write(8,*) propl_ang,' ! property name angle'
    write(8,*) nfrmt_np 
    write(8,*) nfrmt_ep 

    write(8,*) xcbar_min,' ! colour legend xmin'
    write(8,*) ycbar_min,' ! colour legend ymin'
    write(8,*) xcbar_max,' ! colour legend xmax'
    write(8,*) ycbar_max,' ! colour legend ymax'
    write(8,*) cbartl_x ,' ! colour legend label x placement'
    write(8,*) cbarl_sz ,' ! colour legend label size'
    write(8,*) nfrmt_cbar 

    write(8,*) xfbar_min,' ! fill legend xmin'
    write(8,*) yfbar_min,' ! fill legend ymin'
    write(8,*) xfbar_max,' ! fill legend xmax'
    write(8,*) yfbar_max,' ! fill legend ymax'
    write(8,*) fbartl_x ,' ! fill legend label x placement'
    write(8,*) fbarl_sz ,' ! fill legend label size'
    write(8,*) nfrmt_fbar 

    write(8,*) nfrmt_ft ! first-type format
    write(8,*) nfrmt_st ! second-type format
    write(8,*) nfrmt_tt ! third-type format
    write(8,*) bnl_sz ! boundary node symbol size

    write(8,*) sn_sz ! node symbol size
    write(8,*) nfrmt_gen ! general format
    !
    write(8,*) do_obnd,' ! plot outer boundary'
    write(8,*) do_abnd,' ! plot area boundaries'
    write(8,*) do_grid,' ! plot elements'
    write(8,*) do_elnm,' ! plot element numbers'
    write(8,*) do_elsh,' ! plot elements shrunken'
    write(8,*) do_node,' ! plot nodes'
    write(8,*) do_ndnm,' ! plot node numbers'
    write(8,*) (do_title(i),i=1,3) ! plot titles
    write(8,*) do_xaxis,' ! plot x-axis'
    write(8,*) do_xaxl,' ! plot x-axis label'
    write(8,*) do_yaxis,' ! plot y-axis'
    write(8,*) do_yaxl,' ! plot y-axis label'
    write(8,*) do_date,' ! plot date'
    write(8,*) do_comp,' ! plot company name'
    write(8,*) nwx,' ! regular menu x '
    write(8,*) nwy,' ! regular menu y '
    write(8,*) do_segnm,' ! plot segment numbers'
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.ascii_xyc',form='formatted') 
    write(8,*) nn 
    write(8,'(2g30.15)') (x(i),y(i),i=1,nn) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.ascii_in3',form='formatted') 
    write(8,*) ne 
    write(8,'(3i12)') (in(i,1),in(i,2),in(i,3),i=1,ne) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.ascii_seg',form='formatted') 
    write(8,*) nseg 
    write(8,'(2i12)') (seg_node(i,1),seg_node(i,2),i=1,nseg) 
    write(8,'(2i12)') (seg_el(i,1),seg_el(i,2),i=1,nseg) 
    close(8) 
     
     
    open(8,file=cur_prefix(:flen)//'.ascii_gbc',form='formatted') 
    do i=1,nn 
        write(8,*) node(i) 
    end do 
    do i=1,ne 
        write(8,*) elem(i) 
    end do 
    do i=1,nseg 
        write(8,*) seg_is(i) 
    end do 
    write(8,'(3g20.8,i12)') (bc_1(i),bc_2(i),bc_3(i),i=1,nn) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.ascii_ean',form='formatted') 
    write(8,'(8i10)') (el_area(i),i=1,ne) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.ascii_bni',form='formatted') 
    write(8,*) onbn 
    write(8,'(8i10)') (obn(i),i=0,onbn) 
    do i=1,area 
        write(8,*) hole(i) 
        write(8,*) plot_area(i) 
        write(8,*) nbn(i) 
        write(8,'(8i10)') (bn(i,j),j=0,nbn(i)) 
        write(8,*) nbs(i) 
        write(8,'(8i10)') (bs(i,j),j=0,nbs(i)) 
    end do 
    close(8) 
     
    contours_temp=contours 
    fills_temp=fills 
     
    call convert_nprp_ascii 
    call convert_nch_ascii 
    call convert_eprp_ascii 
    call convert_ech_ascii 
    call convert_sch_ascii 
    call convert_bnd_ascii 
    call convert_evec_ascii 
    call convert_rch_ascii 
    call convert_hyd_ascii 
     
    contours=contours_temp 
    fills=fills_temp 
     
    call IWinClose(1) 

end subroutine export_all_ascii                                                     
!----------------------------------------------------------------------
subroutine check_save 
    use gb 
	implicit none

    if(.not. saved) then 
        if(yesno(' Save changes to grid? ',1)) then 
            call save_grid 
        endif 
    endif 

end subroutine check_save                                                           
!----------------------------------------------------------------------
subroutine get_pname(prompt,pname) 
    use gb 
	implicit none

    integer :: len, kexit 
	character*50 fprompt 
    character*(*) prompt,pname 

    call IFillString(fprompt,' ') 
    len=(50-IActualLength(prompt))/2 
    fprompt(len:)=prompt 

    abort=.false. 
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,7) 
    call IFormLoad('w',formdir(:frmlen)//'pname.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormProtection(1,'U') 
    call IFormPutString(1,fprompt) 
    call IFormProtection(1,'P') 
    call IFormPutString(506,pname) 
    call IFormShow 
    ifinit = 506 

    !     Allow the user to edit the form
	do
		call IFormEdit(ifinit,ifexit)  

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('propname.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		case default 
			call IFormGetString(506,pname) 
			call IWinClose(1) 
			return
		end select
    end do 

end subroutine get_pname                                                            
!----------------------------------------------------------------------
subroutine get_prefix 
    use gb 
	implicit none

    integer :: i, kexit, numfil
	logical :: blank 

	integer, parameter :: chng_dir=36

    abort=.false. 
    call form_laf 
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,11) 
    call IFormLoad('w',formdir(:frmlen)//'prefix.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IOsDirName(curdir) 
    call IFormProtection(2,'U') 
    call IFormPutString(2,curdir) 
    call IFormProtection(2,'P') 
    call IFormPutString(501,cur_prefix) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
	do
		call IFormEdit(ifinit,ifexit)  

		kexit=InfoInput(55) 
		
		select case (kexit)
		case (help)  
			call do_help('prefix.edt') 
			ifinit = ifexit 
		case (escape)
			ifexit = 0 
			abort=.true. 
			call IWinClose(1) 
			return 
		
		case (chng_dir) 
			call InControlKey(29,0) 
			call InControlKey(30,0) 
			call new_directory 
			call IFormProtection(2,'U') 
			call IFormPutString(2,curdir) 
			call IFormProtection(2,'P') 
			call IFormShowField(2) 
			call InControlKey(29,129) 
			call InControlKey(30,128) 
			ifinit = ifexit 
			
		case default 
			call IFormGetString(501,cur_prefix) 

			flen=IActualLength(cur_prefix) 
			blank=.true. 
			do  i=1,flen                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
				if(cur_prefix(i:i).ne.' ') blank=.false. 
			end do 
			if(blank .or. flen.eq.0) then 
				call warn_wait('Prefix is all blank') 
				cycle 
			endif 

			numfil=maxfil 
			call IOsDirEntryType('F') 
			call IOsDirList(' ',cur_prefix(:flen)//'.*',filnam,numfil) 
			if (numfil.gt.0) then 
				if(.not. yesno(' File exists...overwrite? ',2)) then 
					cycle
				endif 
			endif 
			call IWinClose(1) 
			return
		
		end select
	end do

end subroutine get_prefix                                                           
!----------------------------------------------------------------------
subroutine import_imp_file 
    use gb 
	implicit none

	integer :: i, k

    ext='.imp' 
    call get_oldfile 
    if(abort) return 

    open(8,file=cur_prefix(:flen)//'.imp') 
    call message(' Reading file '//cur_prefix(:flen)//'.imp...'  & 
    //'please wait ') 
    read(8,'(a)') title(1) 
    call IWinOpen(nwx,nwy,78,25) 
    call IWinOutStringXY(2,3,'Title: ') 
    call IWinOutStringXY(9,3,title(1)) 
     
    read(8,*) nn,ne 
    call IWinOutStringXY(2,4,'Number of nodes: ') 
    call IWinOutIntegerXY(19,4,nn,5) 
    call reallocate_node_arrays(nn) 
    if(yesno(' Does list include node numbers?',2)) then 
        read(8,*,iostat=status) (k,x(k),y(k),i=1,nn) 
		if(status /= 0) then 
			call range_error('FILE READ:','Error reading node coordinates, file:',cur_prefix(:flen)//'.imp') 
			close(8) 
			return
		endif
    else 
        read(8,*,iostat=status) (x(i),y(i),i=1,nn) 
		if(status /= 0) then 
			call range_error('FILE READ:','Error reading node coordinates, file:',cur_prefix(:flen)//'.imp') 
			close(8) 
			return
		endif
    endif 
     
    call IWinOutStringXY(2,10,'Number of elements: ') 
    call IWinOutIntegerXY(22,10,ne,5) 
    call reallocate_element_arrays(ne) 
    
	if(yesno(' Does list include element numbers?',2)) then 
        read(8,*,iostat=status) (k,in(k,1),in(k,2),in(k,3),i=1,ne) 
		if(status /= 0) then 
			call range_error('FILE READ:','Error reading element node lists, file:',cur_prefix(:flen)//'.imp') 
			close(8) 
			return
		endif
    else 
        read(8,*,iostat=status) (in(i,1),in(i,2),in(i,3),i=1,ne) 
		if(status /= 0) then 
			call range_error('FILE READ:','Error reading element node lists, file:',cur_prefix(:flen)//'.imp') 
			close(8) 
			return
		endif
    endif 
    
	if(yesno(' Read element area numbers?',2)) then 
        if(yesno(' Does list include element numbers?',2)) then 
            read(8,*,iostat=status) (k,el_area(k),i=1,ne) 
			if(status /= 0) then 
				call range_error('FILE READ:','Error reading element area numbers, file:',cur_prefix(:flen)//'.imp') 
				close(8) 
				return
			endif
        else 
            read(8,*,iostat=status) (el_area(i),i=1,ne) 
			if(status /= 0) then 
				call range_error('FILE READ:','Error reading element area numbers, file:',cur_prefix(:flen)//'.imp') 
				close(8) 
				return
			endif
        endif 
    else 
        do i=1,ne 
            el_area(i)=1 
        end do 
    endif 
    
	if(yesno(' Plan view?',2)) then 
        plan_view=.true. 
    else 
        plan_view=.false. 
    endif 
     
    call plot_defaults 
    call calc_bandwidth 
    have_grid=.true. 
    saved=.false. 
    call IWinOutCentre(20,'Import read all nodes and elements') 
    call IWinOutCentre(22,'Press any key to continue') 
    call key_pause 
    call IWinClose(1) 
    call IWinClose(1) 
    close(8) 

end subroutine import_imp_file                                                      
!----------------------------------------------------------------------
subroutine save_grid 
    use gb 
	implicit none

	integer :: i, j

    call get_prefix 
    if(abort) return 

	if(title(1)==' ') then
		title(1)=cur_prefix(:flen)
	endif

    call message(' Saving '//cur_prefix(:flen)//'...Please wait ') 
    open(8,file=cur_prefix(:flen)//'.grd',form='formatted') 
    5     format(a) 
    write(8,*) binary_switch,' ! binary/ascii mode'
    write(8,5) (title(i),i=1,3) 
    write(8,*) plan_view,' ! plan-view/cross-section'
    write(8,*) nn,' ! number of nodes '
    write(8,*) ne,' ! number of elements '
    write(8,*) nb,' ! bandwidth '
    write(8,*) area,' ! number of areas '
    !
    write(8,*) xmin,' ! grid x minimum'
    write(8,*) xmax,' ! grid x maximum'
    write(8,*) ymin,' ! grid y minimum'
    write(8,*) ymax,' ! grid y maximum'
    if(zoomed) then 
        write(8,*) o_gxmin,' ! screen x minimum'
        write(8,*) o_gxmax,' ! screen x maximum'
        write(8,*) o_gymin,' ! screen y minimum'
        write(8,*) o_gymax,' ! screen y maximum'
    else 
        write(8,*) gxmin,' ! screen x minimum'
        write(8,*) gxmax,' ! screen x maximum'
        write(8,*) gymin,' ! screen y minimum'
        write(8,*) gymax,' ! screen y maximum'
    endif 
    write(8,*) sx,' ! screen-user x-scale'
    write(8,*) tx,' ! screen-user x-translate'
    write(8,*) sy,' ! screen-user y-scale'
    write(8,*) ty,' ! screen-user y-translate'
    write(8,*) cx,' ! character size in x'
    write(8,*) cy,' ! character size in y'
    write(8,*) accx,' ! mouse precision in x'
    write(8,*) accy,' ! mouse precision in y'
    write(8,*) i_hcdrv,' ! hardcopy driver'
    write(8,*) padj_s,' ! plotted output scale'
    write(8,*) padj_h,' ! plotted output horizontal shift'
    write(8,*) padj_v,' ! plotted output vertical shift'
    write(8,*) i_orient,' ! hardcopy orientation'

    write(8,*) ncol_el,' Element colour number ' 
    write(8,*) ncol_nd,' Node colour number ' 
    write(8,*) ncol_ndnm,' Node number colour number ' 
    write(8,*) ncol_elnm,' Element number colour number ' 
    write(8,*) ncol_ovr,' Overlay colour number ' 
    write(8,*) ncol_tit,' Title colour number ' 
    write(8,*) ncol_vec,' Vector colour number ' 
    write(8,*) ncol_vecn,' Vector name colour number ' 
    write(8,*) ncol_xax,' Xaxis colour number ' 
    write(8,*) ncol_xaxl,' Xaxis label colour number ' 
    write(8,*) ncol_yax,' Yaxis colour number ' 
    write(8,*) ncol_yaxl,' Yaxis label colour number ' 
    write(8,*) ncol_cntr,' Contour colour number ' 
    write(8,*) ncol_cbar,' Colour bar colour number ' 
    write(8,*) ncol_fbar,' Fill bar colour number ' 
    write(8,*) ncol_comp,' Company name colour number ' 
    write(8,*) ncol_date,' Date colour number ' 
    write(8,*) ncol_ob,' Outer boundary colour number ' 
    write(8,*) ncol_ab,' Area boundary colour number ' 
    write(8,*) ncol_fldn,' Field name colour number ' 
    write(8,*) ncol_fldm,' Field marker colour number ' 
    write(8,*) ncol_fldv,' Field values colour number ' 
    write(8,*) ncol_net1,' Net first colour number ' 
    write(8,*) ncol_net2,' Net second colour number ' 
    write(8,*) ncol_pname,' Element property colour number ' 
    write(8,*) ncol_ename,' Element property colour number ' 
    write(8,*) ncol_segnm,' Segment number colour number ' 

    if(zoomed) then 
        write(8,*) o_xstart   ,' ! x-axis start'
        write(8,*) o_xend     ,' ! x-axis end'
        write(8,*) o_xinc     ,' ! x-axis increment'
        write(8,*) o_xax_y    ,' ! x-axis y-placement'
        write(8,*) o_xtic     ,' ! x-axis tic length'
        write(8,*) o_xaxtl_y  ,' ! x-axis tic label y-placement'
        write(8,*) o_xaxtl_sz ,' ! x-axis tic label size'
    else 
        write(8,*) xstart   ,' ! x-axis start'
        write(8,*) xend     ,' ! x-axis end'
        write(8,*) xinc     ,' ! x-axis increment'
        write(8,*) xax_y    ,' ! x-axis y-placement'
        write(8,*) xtic     ,' ! x-axis tic length'
        write(8,*) xaxtl_y  ,' ! x-axis tic label y-placement'
        write(8,*) xaxtl_sz ,' ! x-axis tic label size'
    endif 
    write(8,*) nfrmt_xaxtl 
    write(8,5) xax_label 
    if(zoomed) then 
        write(8,*) o_xaxl_x   ,' ! x-axis label x-placement'
        write(8,*) o_xaxl_y   ,' ! x-axis label y-placement'
    else 
        write(8,*) xaxl_x   ,' ! x-axis label x-placement'
        write(8,*) xaxl_y   ,' ! x-axis label y-placement'
    endif 
    write(8,*) xaxl_sz  ,' ! x-axis label size'

    if(zoomed) then 
        write(8,*) o_ystart,' ! y-axis start'
        write(8,*) o_yend  ,' ! y-axis end'
        write(8,*) o_yinc  ,' ! y-axis increment'
        write(8,*) o_yax_x ,' ! y-axis x-placement'
        write(8,*) o_ytic     ,' ! y-axis tic length'
        write(8,*) o_yaxtl_x  ,' ! y-axis tic label x-placement'
        write(8,*) o_yaxtl_sz ,' ! y-axis tic label size'
    else 
        write(8,*) ystart,' ! y-axis start'
        write(8,*) yend  ,' ! y-axis end'
        write(8,*) yinc  ,' ! y-axis increment'
        write(8,*) yax_x ,' ! y-axis x-placement'
        write(8,*) ytic     ,' ! y-axis tic length'
        write(8,*) yaxtl_x  ,' ! y-axis tic label x-placement'
        write(8,*) yaxtl_sz ,' ! y-axis tic label size'
    endif 
    write(8,*) nfrmt_yaxtl 
    write(8,5) yax_label 
    if(zoomed) then 
        write(8,*) o_yaxl_x   ,' ! y-axis label x-placement'
        write(8,*) o_yaxl_y   ,' ! y-axis label y-placement'
    else 
        write(8,*) yaxl_x   ,' ! y-axis label x-placement'
        write(8,*) yaxl_y   ,' ! y-axis label y-placement'
    endif 
    write(8,*) yaxl_sz  ,' ! y-axis label size'

    write(8,*) (xtit(i),ytit(i),i=1,3),' ! x,y  titles'
    write(8,*) (title_sz(i),i=1,3),' ! x,y  title sizes'
    write(8,5) comp_name 
    write(8,*) xcomp,ycomp,' ! company name placement'
    write(8,*) comp_sz,' ! company name size'
    write(8,*) xdate,ydate,' ! date placement'
    write(8,*) date_sz,' ! date size'
    write(8,*) xfld,yfld,' ! field name placement'
    write(8,*) fld_marker_sz,' ! field marker size'
    write(8,*) fld_value_sz,' ! field data value size'
    ! fred need to add fld_legend_sz but for compatibility with older grids leave as is for now
    write(8,*) nfrmt_fld 
    write(8,*) xvec,yvec,' ! vector name placement'
    write(8,*) vecl_sz,' ! vector name size'
    write(8,*) nfrmt_evec 
    write(8,*) xfirst,yfirst,' ! net 1 name placement'
    write(8,*) xsecond,ysecond,' ! net 2 name placement'
    write(8,*) flo_sz,' ! net name size'
    write(8,*) xprop,yprop,' ! property name placement'
    write(8,*) propl_sz,' ! property name size'
    write(8,*) propl_ang,' ! property name angle'
    write(8,*) nfrmt_np 
    write(8,*) nfrmt_ep 

    write(8,*) xcbar_min,' ! colour legend xmin'
    write(8,*) ycbar_min,' ! colour legend ymin'
    write(8,*) xcbar_max,' ! colour legend xmax'
    write(8,*) ycbar_max,' ! colour legend ymax'
    write(8,*) cbartl_x ,' ! colour legend label x placement'
    write(8,*) cbarl_sz ,' ! colour legend label size'
    write(8,*) nfrmt_cbar 

    write(8,*) xfbar_min,' ! fill legend xmin'
    write(8,*) yfbar_min,' ! fill legend ymin'
    write(8,*) xfbar_max,' ! fill legend xmax'
    write(8,*) yfbar_max,' ! fill legend ymax'
    write(8,*) fbartl_x ,' ! fill legend label x placement'
    write(8,*) fbarl_sz ,' ! fill legend label size'
    write(8,*) nfrmt_fbar 

    write(8,*) nfrmt_ft ! first-type format
    write(8,*) nfrmt_st ! second-type format
    write(8,*) nfrmt_tt ! third-type format
    write(8,*) bnl_sz ! boundary node symbol size

    write(8,*) sn_sz ! node symbol size
    write(8,*) nfrmt_gen ! general format

    write(8,*) do_obnd,' ! plot outer boundary'
    write(8,*) do_abnd,' ! plot area boundaries'
    write(8,*) do_grid,' ! plot elements'
    write(8,*) do_elnm,' ! plot element numbers'
    write(8,*) do_elsh,' ! plot elements shrunken'
    write(8,*) do_node,' ! plot nodes'
    write(8,*) do_ndnm,' ! plot node numbers'
    write(8,*) (do_title(i),i=1,3) ! plot titles
    write(8,*) do_xaxis,' ! plot x-axis'
    write(8,*) do_xaxl,' ! plot x-axis label'
    write(8,*) do_yaxis,' ! plot y-axis'
    write(8,*) do_yaxl,' ! plot y-axis label'
    write(8,*) do_date,' ! plot date'
    write(8,*) do_comp,' ! plot company name'
    write(8,*) nwx,' ! regular menu x '
    write(8,*) nwy,' ! regular menu y '
    write(8,*) do_segnm,' ! plot segment numbers'
    write(8,*) rect_mesh,' ! treat as rectangles'
	write(8,*) structured_numbering,' ! structured numbering'
	write(8,*) paired_elements,' ! paired elements'
	write(8,*) nx,ny, ' ! nx and ny for rectangular mesh'
	write(8,*) number_y_first,' ! number y first'
     
    open(8,file=cur_prefix(:flen)//'.xyc',form='unformatted') 
    write(8) nn 
    write(8) (x(i),y(i),i=1,nn) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.in3',form='unformatted') 
    write(8) ne 
    write(8) (in(i,1),in(i,2),in(i,3),i=1,ne) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.seg',form='unformatted') 
    write(8) nseg 
    write(8) (seg_node(i,1),seg_node(i,2),i=1,nseg) 
    write(8) (seg_el(i,1),seg_el(i,2),i=1,nseg) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.gbc',form='unformatted') 
    do i=1,nn 
        write(8) node(i) 
    end do 
    do i=1,ne 
        write(8) elem(i) 
    end do 
    do i=1,nseg 
        write(8) seg_is(i) 
    end do 
    write(8) (bc_1(i),bc_2(i),bc_3(i),i=1,nn) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.ean',form='unformatted') 
    write(8) (el_area(i),i=1,ne) 
    close(8) 
     
    open(8,file=cur_prefix(:flen)//'.bni',form='unformatted') 
    write(8) onbn 
    write(8) (obn(i),i=0,onbn) 
     
    do i=1,area 
        write(8) hole(i) 
        write(8) plot_area(i) 
        write(8) nbn(i) 
        write(8) (bn(i,j),j=0,nbn(i)) 
        write(8) nbs(i) 
        write(8) (bs(i,j),j=0,nbs(i)) 
    end do 
    close(8) 
     
    call IWinClose(1) 
    saved=.true. 

end subroutine save_grid                                                            
!----------------------------------------------------------------------
subroutine write_2D_mesh_to_gms 
    use gb 
	implicit none

	integer :: i, j
     
    open(8,file=cur_prefix(:flen)//'.2dm',form='formatted') 
    write(8,'(a)') 'MESH2D' 
    write(8,'(a)') 'T1 Written by Grid Builder Routine' 
    write(8,'(a)') 'T2 write_2D_mesh_to_gms' 
    write(8,'(a)') 'T3 GMS finite element grid' 
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        write(8,40) 'E3T',i,(in(i,j),j=1,3),el_area(i) 
        40      format(a3,5(1x,i9)) 
    end do 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        write(8,60) 'ND',i,x(i),y(i),nprop(i) 
        60      format(a2,i9,3(1x,e17.10)) 
    end do 
    close(8) 

end subroutine write_2D_mesh_to_gms                                                 
!----------------------------------------------------------------------
subroutine write_2D_mesh_to_gms_quads 
    use gb 
	implicit none

	integer :: i, i1, i2, i3, i4
     
    !     Assumes triangles 1,2 form a rectangles then 3,4 etc.
    open(8,file=cur_prefix(:flen)//'.as_quads.2dm',form='formatted') 
    write(8,'(a)') 'MESH2D' 
    write(8,'(a)') 'T1 Written by Grid Builder Routine' 
    write(8,'(a)') 'T2 write_2D_mesh_to_gms_quads' 
    write(8,'(a)') 'T3 GMS finite element grid' 
    do  i=1,ne,2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        i1=in(i,1) 
        i2=in(i,2) 
        i3=in(i+1,2) 
        i4=in(i+1,3) 
        write(8,40) 'E4Q',i/2+1,i1,i2,i3,i4,el_area(i) 
        40      format(a3,6i10) 
    end do 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        write(8,60) 'ND',i,x(i),y(i),nprop(i) 
        60      format(a2,i9,1x,3(1x,e17.10)) 
    end do 
    close(8) 
     
    return 
end subroutine write_2D_mesh_to_gms_quads                                           
!----------------------------------------------------------------------
subroutine write_2D_mesh_to_tecplot 
    use gb 
	implicit none

	integer :: i, j, len
     
    len=iactuallength(cur_nprp_name) 
    ofile=cur_prefix(:flen)//'.'//cur_nprp_name(:len)//'.tec.dat' 
    open(98,file=ofile,form='formatted') 
     
    WRITE (98,*) 'VARIABLES=, "X", "Y","Z"' 
    WRITE (98,*) 'ZONE T="' // cur_nprp_name(:len) // '",F=FEPOINT,ET=TRIANGLE,N=', NN, ',E=', NE 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        write(98,*) x(i),y(i),nprop(i) 
        60      format(3g20.8) 
    end do 
     
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        write(98,40) (in(i,j),j=1,3) 
        40      format(3i10) 
    end do 
     
    close(98) 

end subroutine write_2D_mesh_to_tecplot                                             
!----------------------------------------------------------------------
subroutine write_2D_mesh_to_tecplot_quads 
    use gb 
	implicit none

	integer :: i, len
     
    len=iactuallength(cur_nprp_name) 
    ofile=cur_prefix(:flen)//'.'//cur_nprp_name(:len)//'.tec.dat' 
    open(98,file=ofile,form='formatted') 
     
    WRITE (98,*) 'VARIABLES=, "X", "Y","Z"' 
    WRITE (98,*) 'ZONE T="' // cur_nprp_name(:len) // '",F=FEPOINT,ET=QUADRILATERAL,N=', NN, ',E=', NE/2 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        write(98,*) x(i),y(i),nprop(i) 
        60      format(3g20.8) 
    end do 
     
    do  i=1,ne,2                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        write(98,40) in(i,1),in(i,2),in(i+1,2),in(i+1,3)
        40      format(4i10) 
    end do 
     
    close(98) 

end subroutine write_2D_mesh_to_tecplot_quads                                             
