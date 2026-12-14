program gridbldr 
    use gb 
    use version 
	implicit none
     
    call header(0) 
     
     
    call set_up 
    call title_screen 
     
    if(infoopsystem(2).gt.0) then 
        call launch_file 
    endif 
     
    call main_menu 
    call clean_up 
    stop 

end program gridbldr                                                                
!----------------------------------------------------------------------
subroutine initialize_arrays 
    use gb 
	implicit none
     
    ! initial arrays for nodes...
    nn_cur=1 
    call initialize_node_arrays(1000) 
     
    ! initial arrays for elements...
    ne_cur=1 
    call initialize_element_arrays(1000) 
     
    ! initial arrays for boundary nodes...
    no_cur=1 
    nb_cur=1 
    na_cur=1 
    call initialize_boundary_arrays(10,100) 
     
    ! initial arrays for segments...
    ns_cur=1 
    call initialize_segment_arrays(1000) 
     
     
    ! initial arrays for cuts...
    nc_cur=1 
    call initialize_cut_arrays(100) 
     
end subroutine initialize_arrays 
!----------------------------------------------------------------------
subroutine flag_set(nval,flag) 
	implicit none

	integer :: nval
    logical :: flag 
    
    if(nval.eq.1) then 
        flag=.true. 
    else 
        flag=.false. 
    endif 

end subroutine flag_set                                                             
!----------------------------------------------------------------------
subroutine iplt_set(nval,flag) 
	implicit none
     
	integer :: nval
    logical :: flag 
    
    if(flag) then 
        nval=1 
    else 
        nval=2 
    endif 

end subroutine iplt_set                                                             
!----------------------------------------------------------------------
subroutine user_defaults(cnf_file) 
    use gb 
	implicit none
     
    logical def_file 
    character*(*) cnf_file 
     
    inquire(file=cnf_file,exist=def_file) 
    !      open(8,file=cnf_file,form='formatted')
    if(def_file) then 
        read(8,'(a)') comp_name 
        read(8,*) padj_s 
        read(8,*) padj_h 
        read(8,*) padj_v 
        read(8,*) yfac 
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
        read(8,*) binary_switch 
    else 
        comp_name='Groundwater Simulations Group' 
        padj_s=1.0 
        padj_h=0.0 
        padj_v=0.0 
        yfac=1.0 
        !        write(8,'(a)') comp_name
        !        write(8,*) padj_s,' Hardcopy scale factor'
        !        write(8,*) padj_h,' Hardcopy horizontal adjust factor'
        !        write(8,*) padj_v,' Hardcopy vertical adjust factor'
        !        write(8,*) yfac,' Screen distortion factor'
        !        write(8,*) ncol_el,' Element colour number '
        !        write(8,*) ncol_nd,' Node colour number '
        !        write(8,*) ncol_ndnm,' Node number colour number '
        !        write(8,*) ncol_elnm,' Element number colour number '
        !        write(8,*) ncol_ovr,' Overlay colour number '
        !        write(8,*) ncol_tit,' Title colour number '
        !        write(8,*) ncol_vec,' Vector colour number '
        !        write(8,*) ncol_vecn,' Vector name colour number '
        !        write(8,*) ncol_xax,' Xaxis colour number '
        !        write(8,*) ncol_xaxl,' Xaxis label colour number '
        !        write(8,*) ncol_yax,' Yaxis colour number '
        !        write(8,*) ncol_yaxl,' Yaxis label colour number '
        !        write(8,*) ncol_cntr,' Contour colour number '
        !        write(8,*) ncol_cbar,' Colour bar colour number '
        !        write(8,*) ncol_fbar,' Fill bar colour number '
        !        write(8,*) ncol_comp,' Company name colour number '
        !        write(8,*) ncol_date,' Date colour number '
        !        write(8,*) ncol_ob,' Outer boundary colour number '
        !        write(8,*) ncol_ab,' Area boundary colour number '
        !        write(8,*) ncol_fldn,' Field name colour number '
        !        write(8,*) ncol_fldm,' Field marker colour number '
        !        write(8,*) ncol_fldv,' Field values colour number '
        !        write(8,*) ncol_net1,' Net first colour number '
        !        write(8,*) ncol_net2,' Net second colour number '
        !        write(8,*) ncol_pname,' Element property colour number '
        !        write(8,*) ncol_ename,' Element property colour number '
        !        write(8,*) ncol_segnm,' Segment number colour number '
        !        write(8,*) .true.,' Binary file mode if true'
    endif 
    close(8) 

end subroutine user_defaults                                                        
!----------------------------------------------------------------------
subroutine general_menu 
    use gb 
	implicit none

	integer :: i
     
	integer :: iopt
	character(20) :: option_list(13)
	option_list=(/	'Plot',&
					'Zoom +/-', &
					'Restore', &
					'Mouse', &
					'Hardcopy', &
					'Refresh', &
					'Info',  & 
					'Change drive', &
					'Shift menus', &
					'Distance', &
					'Pick mode',  & 
					'Area bn as .DIG', &
					'All area bn as .DIG' &
				/) 

	if(nn == 0) return

    itoolx=infoinput(62) 
    itooly=infoinput(63) 
     
	iopt=1
	do
		call vmenu_general(option_list,13,itoolx,itooly,' ','tool.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			iopt=1
			exit
		case (1)
			call plotedit_menu 
		case(2) 
			call zoom_plot 
		case(3) 
			if(zoomed) call restore_plot 
		case(4) 
			call mouse_pre 
		case(5) 
			call hardcopy_menu 
		case(6) 
			call do_screen_plot 
		case(7)
			call grid_statistics 
		case(8) 
			call change_drive 
		case(9) 
			call key_pause 
			nwx=infoinput(62) 
			nwy=infoinput(63) 
			exit 
		case(10) 
			call pt2pt_distance 
		case(11) 
			call choose_pick_mode 
		case(12) 
			call get_nvalue('Area number? ',i) 
			call write_area_boundary_as_dig(i) 
		case(13) 
			call write_all_area_boundary_as_dig
		end select
	end do

end subroutine general_menu                                                         
!----------------------------------------------------------------------
subroutine range_error(s1,s2,s3) 
    use gb 
	implicit none
     
    character*(*) s1 
    character*(*) s2 
    character*(*) s3 
    call mess_laf 
    call IWinAction('fcp') 
    call IWinOpen(nwx,nwy,50,11) 
    call IWinOutCentre(2,s1) 
    call IWinOutCentre(4,s2) 
    call IWinOutCentre(6,s3) 
    call IWinOutCentre(9,'Press any key to continue') 
    call key_pause 
    call IWinClose (1) 

end subroutine range_error                                                          
!---------------------------------------------------------------------
subroutine optimize_grid 
    use gb 
	implicit none

	integer :: i, j, k, nb_old, kk, max_nb, ik, k4, jj, k5, ndiff
    character*75 label1,label2 
    logical improved 
	 
	integer, allocatable :: jnt(:), newjt(:)

	allocate(jnt(nn),newjt(nn), stat=ialloc)
	call check_alloc(ialloc,'optimize grid work arrays')

    call range_error('Optimization will render all node data',  & 
    'files currently on disk obsolete.  You will be',  & 
    'prompted to confirm optimization.') 

    if(.not. yesno('Optimize anyway? ',2)) return 

    call IGrCharSize(0.5,0.5) 
    call IGrCharJustify('c') 
    open(8,status='scratch',form='unformatted') 
    write(label1,10) nb 
    10    format(' optimizing grid...old bandwidth = ',i5) 
    call message(label1) 
     
    call calc_bandwidth 
    nb_old=nb 
    call node_connections 
    improved=.false. 
    !
    kk=1 
    outer: do
		jnt(:)=0 
		newjt(:)=0 
		max_nb=0 

		ik=obn(kk) 
		newjt(1)=ik 
		jnt(ik)=1 

		i=1 
		k=1 
		do
			k4=nicon(newjt(i)) 
			
			do jj=1,k4 
				k5=icon(newjt(i),jj) 
				if (jnt(k5).eq.0) then 
					k=k+1 
					newjt(k)=k5 
					jnt(k5)=k 
					ndiff=abs(i-k) 
				endif 
				if (ndiff.ge.nb) then
					kk=kk+1 
					if(kk > onbn) exit outer 
					cycle outer
				endif
				if (ndiff.gt.max_nb) max_nb=ndiff 
			end do
			
			if (ndiff.ge.nb) then
				kk=kk+1 
				if(kk > onbn) exit outer 
				cycle outer
			endif

			i=i+1 
			if(k >= nn) exit 
		end do

		if(max_nb.lt.nb) then 
			nb=max_nb 
			write(8) nb 
			write(8) (jnt(j),j=1,nn) 
			rewind(8) 
			improved=.true. 
		endif 
		
		kk=kk+1 
		if(kk > onbn) exit 
	end do outer

    if(improved) then 
        read(8) nb 
        read(8) (jnt(j),j=1,nn) 
        close(8) 
        call shuffle_arrays(jnt) 
    endif 
    
	write(label2,2) nb 
    2     format( 'New bandwidth = ',i5,' ...Press any key to continue ') 
    
	call IWinClose(1) 
    call message(label2) 
    call key_pause 
    call IWinClose(1) 
    saved=.false. 
    recalc_segs=.true. 
    recalc_nicon=.true. 

	deallocate(jnt,newjt)

end subroutine optimize_grid                                                        
!----------------------------------------------------------------------
subroutine calc_bandwidth 
    use gb 
	implicit none

	integer :: l 
     
    nb=0 
    do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        nb=max(nb,abs(in(l,1)-in(l,2))+1,  & 
        abs(in(l,2)-in(l,3))+1,  & 
        abs(in(l,1)-in(l,3))+1) 
    end do 

end subroutine calc_bandwidth                                                       
!----------------------------------------------------------------------
subroutine relax_ch_n 
    use gb 
	implicit none
     
	integer :: i, j
    real(dr) :: maxdiff, tol, xm, ym, diff 
     
    call message(' Relaxing grid...please wait ') 
     
    call node_connections 
     
    tol=(xmax-xmin)/1000. 
    do
		maxdiff=0.0 
		do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			if (check(node(i),chosen) .and. .not.  & 
			(check(node(i),any_bndy) .or. check(node(i),well))) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				xm=0 
				ym=0 
				do  j=1,nicon(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					xm=xm+x(icon(i,j)) 
					ym=ym+y(icon(i,j)) 
				end do 
				diff=sqrt((x(i)-xm/nicon(i))**2  & 
				+(y(i)-ym/nicon(i))**2) 
				maxdiff=max(diff,maxdiff) 
				x(i)=xm/nicon(i) 
				y(i)=ym/nicon(i) 
			endif 
		end do 
		if (maxdiff < tol) exit 
	end do

    saved=.false. 
    call IWinClose(1) 

end subroutine relax_ch_n                                                           
!----------------------------------------------------------------------
subroutine relax_grid 
    use gb 
	implicit none
     
    real(dr) :: i, j, maxdiff,diff,tol 
    real(dr) :: xm, ym 
     
    call message(' Relaxing grid...please wait ') 
     
    call node_connections 
    tol=(xmax-xmin)*1.e-5 
	do
		maxdiff=0.0 
		do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			if (.not. check(node(i),any_bndy) .and.  & 
			.not. check(node(i),well)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				xm=0.0d0 
				ym=0.0d0 
				do  j=1,nicon(i)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					xm=xm+x(icon(i,j)) 
					ym=ym+y(icon(i,j)) 
				end do 
				diff=sqrt((x(i)-xm/nicon(i))**2  & 
				+(y(i)-ym/nicon(i))**2) 
				maxdiff=max(diff,maxdiff) 
				x(i)=xm/nicon(i) 
				y(i)=ym/nicon(i) 
			endif 
		end do 
		if (maxdiff < tol) exit 
	end do

    saved=.false. 
    call IWinClose(1) 

end subroutine relax_grid                                                           
!----------------------------------------------------------------------
subroutine grid_statistics 
    use gb 
	implicit none
     
	integer :: i, mnicon, nd_at
    character(40) ::  current_dir 

	if(.not. have_grid) return
     
    call IOsDirName(current_dir) 
     
    call node_connections 
    mnicon=0 
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        if(nicon(i).gt.mnicon) then 
            mnicon=nicon(i) 
            nd_at=i 
        endif 
    end do 
     
    call mess_laf 
    call IWinOpen(itoolx,itooly,60,21) 
    call IWinOutCentre(1,'Grid statistics') 
    call IWinOutStringXY(25,3,'   CURRENT') 
    call IWinOutStringXY(36,3,'   MAXIMUM') 
     
    call IWinOutStringXY(2,4, 'Nodes') 
    call IWinOutIntegerXY(25,4,nn,10) 
     
    call IWinOutStringXY(2,6, 'Bandwidth ') 
    call IWinOutIntegerXY(25,6,nb,10) 
     
    call IWinOutStringXY(2,7, 'Elements ') 
    call IWinOutIntegerXY(25,7,ne,10) 
    call IWinOutIntegerXY(36,7,maxne,10) 
     
    call IWinOutStringXY(2,9, 'Node connections') 
    call IWinOutIntegerXY(25,9,mnicon,10) 
    call IWinOutIntegerXY(36,9,maxnicon,10) 
    call IWinOutIntegerXY(46,9,nd_at,10) 
     
    call IWinOutStringXY(2,10,'Grid areas') 
    call IWinOutIntegerXY(25,10,area,10) 
     
    call IWinOutStringXY(2,11,'Colour fills') 
    call IWinOutIntegerXY(36,11,maxcfill,10) 
     
    call IWinOutStringXY(2,12,'Outer Boundary nodes') 
    call IWinOutIntegerXY(25,12,onbn,10) 
     
    call IWinOutStringXY(2,14,'Field data points') 
    call IWinOutIntegerXY(25,14,ndata,10) 
     
    call IWinOutStringXY(2,15,'Segments') 
    call IWinOutIntegerXY(25,15,nseg,10) 
    call IWinOutIntegerXY(36,15,maxnseg,10) 
     
    call IWinOutStringXY(2,16,'Max files') 
    call IWinOutIntegerXY(36,16,maxfil,10) 
     
    call IWinOutStringXY(2,18,'Current directory  '//current_dir) 
    call IWinOutStringXY(2,19,'Current prefix     '//cur_prefix) 
     
    call IWinOutCentre(21,'Press any key to continue') 
    call key_pause 
    call IWinClose(1) 

end subroutine grid_statistics                                                      
!----------------------------------------------------------------------
subroutine construct_ob 
    use gb 
	implicit none

	integer :: i, j, in1, in2, in3, nstart, nds, nus
     
    !     construct the array of boundary segment nodes
    call gb_message('Find outer boundary segments...') 
    seg_node(1,1)=in(1,1) 
    seg_node(1,2)=in(1,2) 
    seg_node(2,1)=in(1,2) 
    seg_node(2,2)=in(1,3) 
    seg_node(3,1)=in(1,3) 
    seg_node(3,2)=in(1,1) 
    nseg=3 
    area=1 
    do  i=2,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
         
        in1=in(i,1) 
        in2=in(i,2) 
        in3=in(i,3) 
        call check_seg(in1,in2) 
        call check_seg(in2,in3) 
        call check_seg(in3,in1) 
        call gb_progress(int(real(i)/real(ne)*100)) 
    end do 
     
	call gb_message_close

    !     form array of bnodes
    do  i=1,nn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
        call clear(node(i),out_bndy) 
        call clear(node(i),any_bndy) 
    end do 
    do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        call set(node(seg_node(i,1)),out_bndy) 
        call set(node(seg_node(i,2)),out_bndy) 
        call set(node(seg_node(i,1)),any_bndy) 
        call set(node(seg_node(i,2)),any_bndy) 
!        write(99,*) seg_node(i,1),seg_node(i,2) 
    end do 

    !     form continuous list of boundary nodes
    !     start at an arbitrary point
    nstart=seg_node(1,1) 
    obn(1)=nstart 
    nds=seg_node(1,2) 
    nus=nstart 
    obn(2)=nds 
    onbn=2 
 
    outer: do
		do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
			if(seg_node(i,1).eq.nds) then 
				onbn=onbn+1 
				call reallocate_outer_boundary_arrays(onbn) 
				if(onbn > nn) then
					exit outer
				endif
				obn(onbn)=seg_node(i,2) 
				nds=seg_node(i,2) 
				if(nds == nstart) exit outer
				cycle outer 
			endif 
		end do 
	end do outer
    
	onbn=onbn-1 
    obn(0)=obn(onbn) 

    !     copy information to area 1
    call reallocate_boundary_arrays(1,onbn) 
    nbn(1)=onbn 
    do  j=0,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        bn(1,j)=obn(j) 
    end do 

    call IWinClose(1) 

end subroutine construct_ob                                                         
!----------------------------------------------------------------------
subroutine check_seg(i1,i2) 
    use gb 
	implicit none
     
    integer :: j, k, i1, i2
	logical :: seg
	 
    seg=.true. 
    do j=1,nseg 
		if (i1.eq.seg_node(j,2) .and. i2.eq.seg_node(j,1) .or. i1.eq.seg_node(j,1) .and. i2.eq.seg_node(j,2)) then
			seg=.false. 
			do  k=j,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
				seg_node(k,1)=seg_node(k+1,1) 
				seg_node(k,2)=seg_node(k+1,2) 
			end do 
			nseg=nseg-1 
			exit
		endif 
	end do

    if (seg) then 
        call new_segment(nseg,i1,i2,0,0,0,0) 
    endif 

end subroutine check_seg                                                            
!-----------------------------------------------------------------------
subroutine set(num,prop) 
	implicit none
     
    integer num,prop 
    num=ibset(num,prop) 

end subroutine set                                                                  
!-----------------------------------------------------------------------
subroutine clear(num,prop) 
	implicit none
     
    integer num,prop 
    num=ibclr(num,prop) 

end subroutine clear                                                                
!-----------------------------------------------------------------------
subroutine toggle(num,prop) 
	implicit none
     
    integer num,prop 
    logical check 
    if (check(num,prop)) then 
        call clear(num,prop) 
    else 
        call set(num,prop) 
    endif 

end subroutine toggle                                                               
!-----------------------------------------------------------------------
logical function check(num,prop) 
	implicit none
     
    integer num,prop 
    logical btest 
    check=btest(num,prop) 

end function check                                                                  
!----------------------------------------------------------------------
logical function yesno(string,nopt) 
	use interacter
	implicit none
     
    integer :: len, nopt
	character*(*) :: string 

    call yesno_laf 
    len=len_trim(string)+6 
    if(IMenuYesNo(1,1,string,1,nopt)) then 
        yesno=.true. 
    else 
        yesno=.false. 
    endif 

end function yesno                                                                  
!----------------------------------------------------------------------
integer function my_IMenuTwo(opt1,opt2,prompt,i3,i4) 
    use gb 
	implicit none

	integer :: i3, i4
     
    character*(*) :: opt1, opt2, prompt 

    call menu_laf 
    call InPopup('on') 
    call ICursor('off') 
    my_IMenuTwo=IMenuTwo(opt1,opt2,nwx,nwy,prompt,i3,i4) 

end function my_IMenuTwo                                                            
!----------------------------------------------------------------------
subroutine message(string) 
    use gb 
	implicit none

	integer :: len
    character*(*) :: string 

    len=IActualLength(string) 
    call mess_laf 
    call IWinOpen(nwx,nwy,len+2,1) 
    call IWinOutCentre(1,string) 

end subroutine message                                                              
!----------------------------------------------------------------------
subroutine mess_wait(string) 
    use gb 
	implicit none
     
	integer :: len
    character*(*) :: string 

    len=IActualLength(string) 
    call mess_laf 
    call IWinOpen(nwx,nwy,len+2,1) 
    call IWinOutCentre(1,string) 
    call key_pause 
    call IWinClose(1) 

end subroutine mess_wait                                                            
!----------------------------------------------------------------------
subroutine clean_up 
    use gb 
	implicit none
     
    character*1 :: ds 
     
    ds=char(InfoOpSystem(6)) 
    call IOsDirChange(startdir) 
    call IOsDeleteFile('tfile.tmp') 
    call IOsDeleteFile('pnd.tmp') 
    call IOsDeleteFile('pel.tmp') 
    call IGrQuit 
    !      call IScreenClose
    call IScreenQuit('c') 

end subroutine clean_up                                                             
!-----------------------------------------------------------------------
subroutine do_help(hfile) 
    use gb 
	implicit none
     
	integer :: len, ipos
    character*(*) :: hfile 
    character*80 :: fullpath 

    call mess_laf 
    call IWinAction('fcp') 
     
    len=iactuallength(hfile) 
    fullpath=helpdir(:hlen)//hfile(:len) 
     
    call IWinOpen(nwx,nwy,77,48) 
    ipos=1 
    call IWinBrowseFile(fullpath,0,ipos,' ') 
    call IWinClose(1) 

end subroutine do_help                                                              
!----------------------------------------------------------------------
subroutine indexx(n,arrin,indx,np) 
	implicit none
     
	integer :: i, j, l, n, np, ir, indxt
	real :: q

    real :: arrin(np) 
    integer indx(np) 
    do  j=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        indx(j)=j 
    end do 
    l=n/2+1 
    ir=n 
	
	do
		if(l.gt.1)then 
			l=l-1 
			indxt=indx(l) 
			q=arrin(indxt) 
		else 
			indxt=indx(ir) 
			q=arrin(indxt) 
			indx(ir)=indx(1) 
			ir=ir-1 
			if(ir.eq.1)then 
				indx(1)=indxt 
				return 
			endif 
		endif 
		i=l 
		j=l+l 
		do
			if(j.le.ir)then 
				if(j.lt.ir)then 
					if(arrin(indx(j)).lt.arrin(indx(j+1)))j=j+1 
				endif 
				if(q.lt.arrin(indx(j)))then 
					indx(i)=indx(j) 
					i=j 
					j=j+j 
				else 
					j=ir+1 
				endif 
				cycle
			endif
			exit
		end do
		indx(i)=indxt 
    end do

end subroutine indexx                                                               
!----------------------------------------------------------------------
subroutine indexx2(n,arrin,indx,np) 
	implicit none

	integer :: i, j, l, n, np, ir, indxt, q
     
    integer :: arrin(np), indx(np) 
    do  j=1,n                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        indx(j)=j 
    end do 
    l=n/2+1 
    ir=n 
    do
		if(l.gt.1)then 
			l=l-1 
			indxt=indx(l) 
			q=arrin(indxt) 
		else 
			indxt=indx(ir) 
			q=arrin(indxt) 
			indx(ir)=indx(1) 
			ir=ir-1 
			if(ir.eq.1)then 
				indx(1)=indxt 
				return 
			endif 
		endif 
		i=l 
		j=l+l 
		do
			if(j.le.ir)then 
				if(j.lt.ir)then 
					if(arrin(indx(j)).lt.arrin(indx(j+1)))j=j+1 
				endif 
				if(q.lt.arrin(indx(j)))then 
					indx(i)=indx(j) 
					i=j 
					j=j+j 
				else 
					j=ir+1 
				endif 
				exit
			endif 
		end do
		indx(i)=indxt 
	end do
end subroutine indexx2                                                              
!----------------------------------------------------------------------
subroutine warn_wait(string) 
    use gb 
	implicit none
     
	integer :: len
    character*(*) :: string 
    
    len=IActualLength(string) 
    call mess_laf 
    call IWinOpen(nwx,nwy,len+2,1) 
    call IScreenBell(' ') 
    call IWinOutCentre(1,string) 
    call key_pause 
    call IWinClose(1) 

end subroutine warn_wait                                                            
!----------------------------------------------------------------------
subroutine xy_input(x1,y1) 
    use gb 
	implicit none
     
    real(dr) x1,y1 
	integer :: kexit
    external xyin_form_chk 

    abort=.false. 
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,9) 
    call IFormLoad('w',formdir(:frmlen)//'xyin.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutDouble(501,x1,frmt(nfrmt_gen)) 
    call IFormPutDouble(502,y1,frmt(nfrmt_gen)) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,xyin_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('xy_coord.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return
        case default
			call IFormGetDouble(501,x1) 
			call IFormGetDouble(502,y1) 
			call IWinClose(1) 
			exit
        end select
    end do

end subroutine xy_input                                                             
!----------------------------------------------------------------------
subroutine xyin_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield,iexitk
     
    real(dr) x1_f,y1_f 

	select case (ifield)    
	case (501)  
        call IFormGetDouble(501,x1_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutDouble(501,dble(.5),frmt(nfrmt_gen)) 
        else if(x1_f.lt.val_min) then 
            call warn_wait('X too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutDouble(501,dble(xmin),frmt(nfrmt_gen)) 
        else if(x1_f.gt.val_max) then 
            call warn_wait('X too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutDouble(501,dble(xmax),frmt(nfrmt_gen)) 
        endif 
    case (502) 
        call IFormGetDouble(502,y1_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=502 
            call IFormPutDouble(502,dble(.5),frmt(nfrmt_gen)) 
        else if(y1_f.lt.val_min) then 
            call warn_wait('Y too small...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutDouble(502,dble(xmin),frmt(nfrmt_gen)) 
        else if(y1_f.gt.val_max) then 
            call warn_wait('Y too big...will reset') 
            iexitk=0 
            ifield=502 
            call IFormPutDouble(502,dble(ymax),frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine xyin_form_chk                                                        
!----------------------------------------------------------------------
subroutine get_value(prompt,value,fmt) 
    use gb 
	implicit none
     
    integer :: len
	real :: value
	character(50) :: fprompt 
    character*(*) :: prompt 
    character*(*) :: fmt 
	integer :: kexit
    
	external getrval_form_chk 

    call IFillString(fprompt,' ') 
    len=(50-IActualLength(prompt))/2 
    fprompt(len:)=prompt 

    abort=.false. 
    call form_laf 
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,7) 
    call IFormLoad('w',formdir(:frmlen)//'getrval.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormProtection(1,'U') 
    call IFormPutString(1,fprompt) 
    call IFormProtection(1,'P') 
    call IFormPutReal(501,value,fmt) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,getrval_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('real_val.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return
        case default
			call IFormGetReal(501,value) 
			call IWinClose(1) 
            exit
        end select
    end do

end subroutine get_value                                                            
!----------------------------------------------------------------------
subroutine getrval_form_chk(ifield,iexitk) 
    use gb 
	implicit none
     
	integer :: ifield,iexitk
	real :: value_f

    select case ( ifield)
	case (501) 
        call IFormGetReal(501,value_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,0.0,frmt(nfrmt_gen)) 
        else if(value_f.lt.val_min) then 
            call warn_wait('Value too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_min,frmt(nfrmt_gen)) 
        else if(value_f.gt.val_max) then 
            call warn_wait('Value too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,val_max,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine getrval_form_chk                                                     
!----------------------------------------------------------------------
subroutine get_nvalue(prompt,nvalue) 
    use gb 
	implicit none
     
    integer :: len, nvalue
	character(50) :: fprompt 
    character*(*) :: prompt 
	integer :: kexit
    
	external getnval_form_chk 
    
    call IFillString(fprompt,' ') 
    len=(50-IActualLength(prompt))/2 
    fprompt(len:)=prompt 

    abort=.false. 
    call form_laf 
     
    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,50,7) 
    call IFormLoad('w',formdir(:frmlen)//'getnval.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormProtection(1,'U') 
    call IFormPutString(1,fprompt) 
    call IFormProtection(1,'P') 
    call IFormPutInteger(501,nvalue) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,getnval_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('int_val.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return
        case default
			call IFormGetInteger(501,nvalue) 
			call IWinClose(1) 
            exit
        end select
    end do

end subroutine get_nvalue                                                           
!----------------------------------------------------------------------
subroutine getnval_form_chk(ifield,iexitk) 
    use gb 
	implicit none
     
	integer :: ifield,iexitk, nvalue_f

    select case (ifield)
	case (501) 
        call IFormGetInteger(501,nvalue_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,0) 
        else if(nvalue_f.lt.nval_min) then 
            call warn_wait('Value too small...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,nval_min) 
        else if(nvalue_f.gt.nval_max) then 
            call warn_wait('Value too big...will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,nval_max) 
        endif 
    end select 

end subroutine getnval_form_chk                                                     
!----------------------------------------------------------------------
character*20 function fmt_str(val,nfrmt) 
    use gb 
	implicit none

	integer :: nfrmt
	real :: val
     
    if (nfrmt.eq.1) then 
        call IntegerToString(nint(val),fmt_str,'(I20)') 
    else 
        call IRealToString(val,fmt_str,frmt(nfrmt)) 
    endif 

end function fmt_str                                                                
!----------------------------------------------------------------------
subroutine c_gp_form 
    use gb 
	implicit none
     
	integer :: kexit
    external c_gp_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(itoolx,itooly,54,11) 
    call IFormLoad('w',formdir(:frmlen)//'genplot.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutReal(501,sn_sz,frmt(nfrmt_gen)) 
    call IFormPutReal(505,cx,frmt(nfrmt_gen)) 
    call IFormPutMenu(506,frmt,11,nfrmt_gen) 
    call IFormPopUpMenu(506,11) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,c_gp_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('genplot.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return
        case default
			call IWinClose(1) 
			call IFormGetReal(501,sn_sz) 
			call IFormGetReal(505,cx) 
			call IFormGetMenu(506,nfrmt_gen) 
			cy=cx*0.8 
			call do_screen_plot 
            exit
        end select
    end do

end subroutine c_gp_form                                                            
!----------------------------------------------------------------------
subroutine c_gp_form_chk(ifield,iexitk) 
    use gb 
	implicit none
     
	integer :: ifield,iexitk
	real :: sn_sz_f, cx_f

    select case (ifield)
	case (501)  
        call IFormGetReal(501,sn_sz_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.0,frmt(nfrmt_gen)) 
        else if(sn_sz_f.le.0.0) then 
            call warn_wait  & 
            ('Node plot size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutReal(501,1.,frmt(nfrmt_gen)) 
        endif 
    case (505) 
        call IFormGetReal(505,cx_f) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,1.0,frmt(nfrmt_gen)) 
        else if(cx_f.le.0.0) then 
            call warn_wait  & 
            ('Overall character size <= 0.0 ... will reset') 
            iexitk=0 
            ifield=505 
            call IFormPutReal(505,.1,frmt(nfrmt_gen)) 
        endif 
    end select 

end subroutine c_gp_form_chk                                                        
!------------------------------------------------------------------------
subroutine lcase(string) 
	implicit none
     
    character*40 :: string 
    integer :: length,i,j 
    length=len(string) 
    do i=1,length 
        j=ichar(string(i:i)) 
        if(j.ge.65 .and. j.le.90) then 
            j=j+32 
            string(i:i)=char(j) 
        endif 
    end do 
     
end subroutine lcase 
!----------------------------------------------------------------------
subroutine header(iunit)
	use version
	implicit none

    integer :: iunit, len

    write(iunit,*) '************************************************************************* '
    write(iunit,*) '*                                                                       * '
	len=len_trim(local_name)
    write(iunit,'(1x,a)') local_name(:len)
    write(iunit,*) '*                                                                       * '
	len=len_trim(local_version)
    write(iunit,'(1x,2a,T74,a)') '*   REVISION:   ',local_version(:len),'*'
	len=len_trim(build_date)
    write(iunit,'(1x,2a,T74,a)') '*   BUILD DATE: ',build_date(:len),'*'

	if(index(local_version,'M') > 0 .or. index(local_version,'S') > 0 .or. index(local_version,':') > 0) then  
		len=len_trim(local_dir)
		write(iunit,'(1x,2a,T74,a)') '*   DIRECTORY:  ',local_dir(:len),'*'	
		write(iunit,*) '*                                                                       * '
		write(iunit,*) '*   REPOSITORY INFORMATION:                                             *'
		len=len_trim(repo_1)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_1(:len),'*'	
		len=len_trim(repo_2)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_2(:len),'*'	
		len=len_trim(repo_3)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_3(:len),'*'	
		len=len_trim(repo_4)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_4(:len),'*'	
		len=len_trim(repo_5)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_5(:len),'*'	
		len=len_trim(repo_6)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_6(:len),'*'	
		len=len_trim(repo_7)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_7(:len),'*'	
		len=len_trim(repo_8)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_8(:len),'*'	
		len=len_trim(repo_9)
		write(iunit,'(1x,2a,T74,a)') '*   ',repo_9(:len),'*'	
		write(iunit,*) '*                                                                       * '
	endif
    write(iunit,*) '*                                                                       * '
    write(iunit,*) '*   (c) Rob McLaren                                                     * '
    write(iunit,*) '*                                                                       * '
    write(iunit,*) '************************************************************************* '

	write(iunit,*) ' '
end subroutine header

