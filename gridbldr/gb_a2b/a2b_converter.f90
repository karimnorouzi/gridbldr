!----------------------------------------------------------------------
program gb_ascii_to_binary_converter

	use gb_a2b

	character*80 :: fname
	
	open(55,file='gb_a2b.control',status='unknown')
	read(55,'(a)') cur_prefix
	flen=index(cur_prefix,' ')-1

    call read_basic_ascii
	call write_basic_binary

	read_optional_file_list: do
		read(55,'(a)',iostat=status) fname
		if(status /= 0) exit read_optional_file_list
		
		if(index(fname,'.ascii_bc.') /= 0) then 
			write(*,*) ' Converting '//fname
			call convert_bnd_binary(fname)

        else if(index(fname,'.ascii_evec.') /= 0) then 
			write(*,*) ' Converting '//fname
			call convert_evec_binary(fname)

        else if(index(fname,'.ascii_echos.') /= 0) then 
			write(*,*) ' Converting '//fname
			call convert_ech_binary(fname)

        else if(index(fname,'.ascii_np_ech_as_quads.') /= 0) then 
			write(*,*) ' Converting '//fname
			call convert_ech_as_quads_binary(fname)

        else if(index(fname,'.ascii_eprop.') /= 0) then 
			write(*,*) ' Converting '//fname
			call convert_eprp_binary(fname)

        else if(index(fname,'.ascii_nchos.') /= 0) then 
			write(*,*) ' Converting '//fname
			call convert_nch_binary(fname)

        else if(index(fname,'.ascii_nprop.') /= 0) then 
			write(*,*) ' Converting '//fname
			call convert_nprp_binary(fname)

!        else if(index(fname,'.ascii_reach.') /= 0) then 
!			write(*,*) ' Converting '//fname
			!call convert_rch_binary

!        else if(index(fname,'.ascii_schos.') /= 0) then 
!			write(*,*) ' Converting '//fname
			!call convert_sch_binary

!        else if(index(fname,'.ascii_hydrograph.') /= 0) then 
!			write(*,*) ' Converting '//fname
			!call convert_hyd_binary
        
		else
			write(*,*) ' ????? '//fname

		endif
	end do read_optional_file_list 

end program gb_ascii_to_binary_converter
!----------------------------------------------------------------------
subroutine convert_evec_binary(fname)
	use gb_a2b

	character*(*) :: fname

	len=len_trim(fname)
	call read_evec_file_ascii(fname(:len))

    itrunc=index(fname,'.ascii_evec.')

	cur_evec_prefix=fname(itrunc+12:)
	fname=cur_prefix(:flen)//'.evec.'//cur_evec_prefix
	call save_evec_file(fname)

end subroutine convert_evec_binary
!----------------------------------------------------------------------
subroutine read_evec_file_ascii(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='formatted')
	read(9,'(a)') cur_evec_name
	read(9,*) (evx(i),evy(i),i=1,ne)
	close(9)

end	subroutine read_evec_file_ascii
!----------------------------------------------------------------------
subroutine save_evec_file(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='unformatted')
	write(9) cur_evec_name
	write(9) (evx(i),evy(i),i=1,ne)
	write(9) nvx_e,nvy_e,vsc_e,asc_e

	close(9)

end subroutine save_evec_file
!----------------------------------------------------------------------
subroutine convert_bnd_binary(fname)
	use gb_a2b

	character*(*) :: fname

	len=len_trim(fname)
	call read_bnd_file_ascii(fname(:len))

    itrunc=index(fname,'.ascii_bc.')

	cur_bnd_prefix=fname(itrunc+10:)
	fname=cur_prefix(:flen)//'.bc.'//cur_bnd_prefix
	call save_bnd_file(fname)

end subroutine convert_bnd_binary
!----------------------------------------------------------------------
	subroutine read_bnd_file_ascii(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='formatted')
	read(9,'(a)') cur_bnd_name
	do i=1,nn
		read(9,*) node(i)
	end do
	read(9,'(3g20.8)') (bc_1(i),bc_2(i),bc_3(i),i=1,nn)
	close(9)

	return
	end

!----------------------------------------------------------------------
subroutine save_bnd_file(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='unformatted')
	write(9) cur_bnd_name
	do i=1,nn
		write(9) node(i)
	end do
	write(9) (bc_1(i),bc_2(i),bc_3(i),i=1,nn)

	close(9)

end subroutine save_bnd_file
!----------------------------------------------------------------------
subroutine convert_ech_binary(fname)
	use gb_a2b

	character*(*) :: fname

	len=len_trim(fname)
	call read_ech_file_ascii(fname(:len))

    itrunc=index(fname,'.ascii_echos.')

	cur_ech_prefix=fname(itrunc+13:)
	fname=cur_prefix(:flen)//'.echos.'//cur_ech_prefix
	call save_ech_file(fname)

end subroutine convert_ech_binary
!----------------------------------------------------------------------
subroutine read_ech_file_ascii(fname)
	use gb_a2b
	character(*) :: fname

	logical,allocatable :: togon(:)
	allocate(togon(ne),stat=ialloc)

	open(9,file=fname,status='unknown',form='formatted')
	read(9,'(a)') cur_ech_name
	read(9,*) (togon(i),i=1,ne)

	do i=1,ne
		call clear(elem(i),chosen)
		if(togon(i)) then
			call set(elem(i),chosen)
		endif
	end do
end subroutine read_ech_file_ascii
!----------------------------------------------------------------------
subroutine save_ech_file(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='unformatted')
	write(9) cur_ech_name
	write(9) (check(elem(i),chosen),i=1,ne)
	close(9)

end subroutine save_ech_file
!----------------------------------------------------------------------
subroutine convert_ech_as_quads_binary(fname)
	use gb_a2b

	character*(*) :: fname

	len=len_trim(fname)
	call read_ech_as_quads_file_ascii(fname(:len))

    itrunc=index(fname,'.ascii_np_ech_as_quads.')

	cur_ech_prefix=fname(itrunc+23:)
	fname=cur_prefix(:flen)//'.np_ech_as_quads.'//cur_ech_prefix
	call save_ech_as_quads_file(fname)

end subroutine convert_ech_as_quads_binary
!----------------------------------------------------------------------
subroutine read_ech_as_quads_file_ascii(fname)
	use gb_a2b
	character(*) :: fname

	logical,allocatable :: togon(:)
	allocate(togon(ne),stat=ialloc)

	open(9,file=fname,status='unknown',form='formatted')
	read(9,'(a)') cur_ech_name
	read(9,*) (togon(i),i=1,ne,2)

	do i=1,ne,2
		call clear(elem(i),chosen)
		call clear(elem(i+1),chosen)
		if(togon(i)) then
			call set(elem(i),chosen)
			call set(elem(i+1),chosen)
		endif
	end do
end subroutine read_ech_as_quads_file_ascii
!----------------------------------------------------------------------
subroutine save_ech_as_quads_file(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='unformatted')
	write(9) cur_ech_name
	write(9) (check(elem(i),chosen),i=1,ne,2)
	close(9)

end subroutine save_ech_as_quads_file
!----------------------------------------------------------------------
subroutine convert_eprp_binary(fname)
	use gb_a2b

	character*(*) :: fname

	len=len_trim(fname)
	call read_eprp_file_ascii(fname(:len))

    itrunc=index(fname,'.ascii_eprop.')

	cur_eprp_prefix=fname(itrunc+13:)
	fname=cur_prefix(:flen)//'.eprop.'//cur_eprp_prefix
	call save_eprp_file(fname)

end subroutine convert_eprp_binary
!----------------------------------------------------------------------
subroutine read_eprp_file_ascii(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='formatted')
	read(9,'(a)') cur_eprp_name
	read(9,*) (eprop(i),i=1,ne)
	read(9,*) cmin_e,cmax_e,cint_e,ecol_tot
	read(9,*) contours,fills
	read(9,*) do_econtours,do_ecolours
	read(9,*) xprop,yprop,propl_sz,propl_ang
	read(9,*) nfrmt_func
	! legend parameters
	read(9,*) xcbar_min,ycbar_min,xcbar_max,ycbar_max
	read(9,*) cbartl_x,cbarl_sz
	read(9,*) nfrmt_cbar
	read(9,*) xfbar_min,yfbar_min,xfbar_max,yfbar_max
	read(9,*) fbartl_x,fbarl_sz
	read(9,*) nfrmt_fbar
	read(9,*) ecfill_tot
	read(9,*) isort_e

	close(9)

end subroutine read_eprp_file_ascii

!----------------------------------------------------------------------
subroutine save_eprp_file(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='unformatted')
	write(9) cur_eprp_name
	write(9) (eprop(i),i=1,ne)
	write(9) cmin_e,cmax_e,cint_e,ecol_tot
	write(9) contours,fills
	write(9) do_econtours,do_ecolours
	write(9) xprop,yprop,propl_sz,propl_ang
	write(9) nfrmt_func
	! legend parameters
	write(9) xcbar_min,ycbar_min,xcbar_max,ycbar_max
	write(9) cbartl_x,cbarl_sz
	write(9) nfrmt_cbar
	write(9) xfbar_min,yfbar_min,xfbar_max,yfbar_max
	write(9) fbartl_x,fbarl_sz
	write(9) nfrmt_fbar
	write(9) ecfill_tot
	write(9) isort_e

	close(9)

end subroutine save_eprp_file
!----------------------------------------------------------------------
subroutine convert_nch_binary(fname)
	use gb_a2b

	character*(*) :: fname

	len=len_trim(fname)
	call read_nch_file_ascii(fname(:len))

    itrunc=index(fname,'.ascii_nchos.')

	cur_nch_prefix=fname(itrunc+13:)
	fname=cur_prefix(:flen)//'.nchos.'//cur_nch_prefix
	call save_nch_file(fname)

end subroutine convert_nch_binary
!----------------------------------------------------------------------
subroutine read_nch_file_ascii(fname)
	use gb_a2b
	character(*) :: fname

	logical,allocatable :: togon(:)
	allocate(togon(nn),stat=ialloc)

	open(9,file=fname,status='unknown',form='formatted')
	read(9,'(a)') cur_nch_name
	read(9,*) (togon(i),i=1,nn)

	do i=1,nn
		call clear(node(i),chosen)
		if(togon(i)) then
			call set(node(i),chosen)
		endif
	end do
end subroutine read_nch_file_ascii
!----------------------------------------------------------------------
subroutine save_nch_file(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='unformatted')
	write(9) cur_nch_name
	write(9) (check(node(i),chosen),i=1,nn)
	close(9)

end subroutine save_nch_file
!----------------------------------------------------------------------
subroutine convert_nprp_binary(fname)
	use gb_a2b

	character*(*) :: fname

	len=len_trim(fname)
	call read_nprp_file_ascii(fname(:len))

    itrunc=index(fname,'.ascii_nprop.')

	cur_nprp_prefix=fname(itrunc+13:)
	fname=cur_prefix(:flen)//'.nprop.'//cur_nprp_prefix
	call save_nprp_file(fname)

end subroutine convert_nprp_binary
!----------------------------------------------------------------------
subroutine read_nprp_file_ascii(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='formatted')
	read(9,'(a)') cur_nprp_name
	read(9,*) (nprop(i),i=1,nn)
	read(9,*) cmin_n,cmax_n,cint_n,ncol_tot
	read(9,*) contours,fills
	read(9,*) do_ncontours,do_ncolours
	read(9,*) xprop,yprop,propl_sz,propl_ang
	read(9,*) nfrmt_func
	! legend parameters
	read(9,*) xcbar_min,ycbar_min,xcbar_max,ycbar_max
	read(9,*) cbartl_x,cbarl_sz
	read(9,*) nfrmt_cbar
	read(9,*) xfbar_min,yfbar_min,xfbar_max,yfbar_max
	read(9,*) fbartl_x,fbarl_sz
	read(9,*) nfrmt_fbar
	read(9,*) ncfill_tot
	read(9,*) isort_n

	close(9)

end subroutine read_nprp_file_ascii

!----------------------------------------------------------------------
subroutine save_nprp_file(fname)
	use gb_a2b
	character(*) :: fname

	open(9,file=fname,status='unknown',form='unformatted')
	write(9) cur_nprp_name
	write(9) (nprop(i),i=1,nn)
	write(9) cmin_n,cmax_n,cint_n,ncol_tot
	write(9) contours,fills
	write(9) do_ncontours,do_ncolours
	write(9) xprop,yprop,propl_sz,propl_ang
	write(9) nfrmt_func
	! legend parameters
	write(9) xcbar_min,ycbar_min,xcbar_max,ycbar_max
	write(9) cbartl_x,cbarl_sz
	write(9) nfrmt_cbar
	write(9) xfbar_min,yfbar_min,xfbar_max,yfbar_max
	write(9) fbartl_x,fbarl_sz
	write(9) nfrmt_fbar
	write(9) ncfill_tot
	write(9) isort_n

	close(9)

end subroutine save_nprp_file
!----------------------------------------------------------------------
subroutine read_basic_ascii
	use gb_a2b
	
	write(*,*) ' Converting '//cur_prefix(:flen)//' to BINARY'
	open(8,file=cur_prefix(:flen)//'.ascii_grd',form='formatted')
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
	if(zoomed) then
		read(8,*) o_gxmin
		read(8,*) o_gxmax
		read(8,*) o_gymin
		read(8,*) o_gymax
	else
		read(8,*) gxmin
		read(8,*) gxmax
		read(8,*) gymin
		read(8,*) gymax
	endif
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

	if(zoomed) then
		read(8,*) o_xstart   
		read(8,*) o_xend     
		read(8,*) o_xinc     
		read(8,*) o_xax_y    
		read(8,*) o_xtic     
		read(8,*) o_xaxtl_y  
		read(8,*) o_xaxtl_sz 
	else
		read(8,*) xstart  
		read(8,*) xend    
		read(8,*) xinc    
		read(8,*) xax_y   
		read(8,*) xtic    
		read(8,*) xaxtl_y 
		read(8,*) xaxtl_sz
	endif
	read(8,*) nfrmt_xaxtl
	read(8,5) xax_label
	if(zoomed) then
		read(8,*) o_xaxl_x 
		read(8,*) o_xaxl_y 
	else
		read(8,*) xaxl_x   
		read(8,*) xaxl_y   
	endif
	read(8,*) xaxl_sz 

	if(zoomed) then
		read(8,*) o_ystart
		read(8,*) o_yend  
		read(8,*) o_yinc  
		read(8,*) o_yax_x 
		read(8,*) o_ytic    
		read(8,*) o_yaxtl_x 
		read(8,*) o_yaxtl_sz
	else
		read(8,*) ystart
		read(8,*) yend  
		read(8,*) yinc  
		read(8,*) yax_x 
		read(8,*) ytic    
		read(8,*) yaxtl_x 
		read(8,*) yaxtl_sz
	endif
	read(8,*) nfrmt_yaxtl
	read(8,5) yax_label
	if(zoomed) then
		read(8,*) o_yaxl_x  
		read(8,*) o_yaxl_y  
	else
		read(8,*) yaxl_x   
		read(8,*) yaxl_y   
	endif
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
	! fred need to add fld_legend_sz but for compatibility with older grids leave as is for now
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

	open(8,file=cur_prefix(:flen)//'.ascii_xyc',form='formatted')
	read(8,*) nn
	read(8,'(2g30.15)') (x(i),y(i),i=1,nn)
	close(8)

	open(8,file=cur_prefix(:flen)//'.ascii_in3',form='formatted')
	read(8,*) ne
	read(8,'(3i12)') (in(i,1),in(i,2),in(i,3),i=1,ne)
	close(8)

	open(8,file=cur_prefix(:flen)//'.ascii_seg',form='formatted')
	read(8,*) nseg
	read(8,'(2i12)') (seg_node(i,1),seg_node(i,2),i=1,nseg)
	read(8,'(2i12)') (seg_el(i,1),seg_el(i,2),i=1,nseg)
	close(8)


	open(8,file=cur_prefix(:flen)//'.ascii_gbc',form='formatted')
	do i=1,nn
		read(8,*) node(i)
	end do
	do i=1,ne
		read(8,*) elem(i)
	end do
	do i=1,nseg
		read(8,*) seg_is(i)
	end do
	read(8,'(3g20.8)') (bc_1(i),bc_2(i),bc_3(i),i=1,nn)
	close(8)

	open(8,file=cur_prefix(:flen)//'.ascii_ean',form='formatted')
	read(8,'(8i10)') (el_area(i),i=1,ne)
	close(8)

	open(8,file=cur_prefix(:flen)//'.ascii_bni',form='formatted')
    read(8,*) onbn 
    read(8,'(8i10)') (obn(i),i=0,onbn) 
    do i=1,area 
		read(8,*) hole(i)
		read(8,*) plot_area(i)
		read(8,*) nbn(i)
		read(8,'(8i10)') (bn(i,j),j=0,nbn(i))
		read(8,*) nbs(i)
		read(8,'(8i10)') (bs(i,j),j=0,nbs(i))
	end do
	close(8)

end subroutine read_basic_ascii

!----------------------------------------------------------------------
subroutine write_basic_binary
	use gb_a2b

	write(*,*) ' Saving '//cur_prefix(:flen)//' as BINARY'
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
    close(8) 
     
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

end subroutine write_basic_binary
!-----------------------------------------------------------------------
      subroutine set(num,prop)
      integer num,prop
      num=ibset(num,prop)
      return
      end
!-----------------------------------------------------------------------
      subroutine clear(num,prop)
      integer num,prop
      num=ibclr(num,prop)
      return
      end
!-----------------------------------------------------------------------
      subroutine toggle(num,prop)
      integer num,prop
      logical check
      if (check(num,prop)) then
        call clear(num,prop)
      else
        call set(num,prop)
      endif
      return
      end
!-----------------------------------------------------------------------
      logical function check(num,prop)
      integer num,prop
      logical btest
      check=btest(num,prop)
      return
      end

