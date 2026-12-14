!----------------------------------------------------------------------
subroutine remove_n4conn 
    use gb 
	implicit none     

	integer :: i, j, k, l1, l2, l3, l4, n1, n2, n3, j1, a1, a2 

    call calc_segs 
     
    if(recalc_nicon) call node_connections 
     
    node_loop: do i=1,nn 
        if(nicon(i).eq.4 .and. .not. check(node(i),any_bndy))  then 
            j=1 
            seg1_loop: do 
                if(seg_node(j,1).eq.i .or. seg_node(j,2).eq.i) then 
                    l1=seg_el(j,1) 
                    l2=seg_el(j,2) 
                    call combine_els(i,l1,l2,n1,n2,n3) 
                    j1=n2 
                    k=j+1 
                    seg2_loop: do 
                        if(seg_node(k,1).eq.i .or. seg_node(k,2).eq.i)  & 
                        then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
                            l3=seg_el(k,1) 
                            l4=seg_el(k,2) 
                            if(l3.ne.l1 .and. l3.ne.l2 .and.  & 
                            l4.ne.l1 .and. l4.ne.l2) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
                                call combine_els(i,l3,l4,n1,n2,n3) 
                                call delete_segs(i) 
                                a1=el_area(l1) 
                                a2=el_area(l2) 
                                call new_segment(nseg,n1,n3,a1,a2,l1,  & 
                                l3) 
                                if(l4.gt.l2) then 
                                    call delete_el(l4) 
                                    call delete_el(l2) 
                                else 
                                    call delete_el(l2) 
                                    call delete_el(l4) 
                                endif 
                                call draw_node(i,blue,.5) 
                                call delete_nd(i) 
                                recalc_segs=.true. 
                                recalc_nicon=.true. 
                                cycle node_loop 
                            endif 
                        endif 
                        k=k+1 
                        if(k.gt.nseg) exit seg2_loop 
                    end do seg2_loop 
                endif 
                j=j+1 
                if(j.gt.nseg) exit seg1_loop 
            end do seg1_loop 
        endif 
    end do node_loop 
     
     
    call calc_segs 
     
end subroutine remove_n4conn                                                        
!----------------------------------------------------------------------
subroutine delete_segs(n1) 
    use gb 
	implicit none     

	integer :: i, nseg_old, n1
    
	nseg_old=nseg 
    i=1 
    do 
		if(seg_node(i,1).eq.n1 .or. seg_node(i,2).eq.n1) then 
			if(i.lt.nseg) then 
				seg_node(i,1)=seg_node(nseg,1) 
				seg_node(i,2)=seg_node(nseg,2) 
				seg_el(i,1)=seg_el(nseg,1) 
				seg_el(i,2)=seg_el(nseg,2) 
			endif 
			nseg=nseg-1 
			i=i-1 
		endif 
		i=i+1 
		if(i > nseg) exit
	end do	 
     
end subroutine delete_segs                                                          
!----------------------------------------------------------------------
subroutine delete_el(l1) 
    use gb 
	implicit none     

	integer :: i, l1

    if(l1.lt.ne) then 
        in(l1,1)=in(ne,1) 
        in(l1,2)=in(ne,2) 
        in(l1,3)=in(ne,3) 
        elem(l1)=elem(ne) 
        el_area(l1)=el_area(ne) 
    endif 
    do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        if(seg_el(i,1).eq.ne) seg_el(i,1)=l1 
        if(seg_el(i,2).eq.ne) seg_el(i,2)=l1 
    end do 
    ne=ne-1 

end subroutine delete_el                                                            
!----------------------------------------------------------------------
subroutine delete_nd(n1) 
    use gb 
	implicit none   
	
	integer :: i, l, n1  

    if(n1.lt.nn) then 
        x(n1)=x(nn) 
        y(n1)=y(nn) 
        node(n1)=node(nn) 
        do  l=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
            if(in(l,1).eq.nn) in(l,1)=n1 
            if(in(l,2).eq.nn) in(l,2)=n1 
            if(in(l,3).eq.nn) in(l,3)=n1 
        end do 
    endif 
    do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        if(seg_node(i,1).eq.nn) seg_node(i,1)=n1 
        if(seg_node(i,2).eq.nn) seg_node(i,2)=n1 
    end do 
    nn=nn-1 
     
end subroutine delete_nd                                                            
!----------------------------------------------------------------------
subroutine combine_els(i,l1,l2,n1,n2,n3) 
    use gb 
	implicit none 
	
	integer :: i, j, l1, l2, nu, ndl, n1, n2, n3
	integer :: i11, i12, i13    
	integer :: i21, i22, i23    

    i11=in(l1,1) 
    i12=in(l1,2) 
    i13=in(l1,3) 
    i21=in(l2,1) 
    i22=in(l2,2) 
    i23=in(l2,3) 
    if(i11.eq.i) then 
        nu=i12 
        ndl=i13 
    else if(i12.eq.i) then 
        nu=i13 
        ndl=i11 
    else 
        nu=i11 
        ndl=i12 
    endif 
     
    if(i21.eq.i) then 
        if(i22.eq.ndl) then 
            n1=nu 
            n2=ndl 
            n3=i23 
        else 
            n1=i22 
            n2=nu 
            n3=ndl 
        endif 
    else if(i22.eq.i) then 
        if(i23.eq.ndl) then 
            n1=nu 
            n2=ndl 
            n3=i21 
        else 
            n1=i23 
            n2=nu 
            n3=ndl 
        endif 
    else if(i23.eq.i) then 
        if(i21.eq.ndl) then 
            n1=nu 
            n2=ndl 
            n3=i22 
        else 
            n1=i21 
            n2=nu 
            n3=ndl 
        endif 
    endif 
    in(l1,1)=n1 
    in(l1,2)=n2 
    in(l1,3)=n3 
    do  j=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        if(seg_el(j,1).eq.l2) then 
            seg_el(j,1)=l1 
        endif 
        if(seg_el(j,2).eq.l2) then 
            seg_el(j,2)=l1 
        endif 
    end do 

end subroutine combine_els                                                          
!----------------------------------------------------------------------
subroutine set_ob_ab 
    use gb 
	implicit none 
	
	integer :: i, j    

    do  j=1,onbn 
        call set(node(obn(j)),out_bndy) 
        call set(node(obn(j)),b_2nd_type) 
    end do 
     
    DO i=1,area 
        do  j=1,nbn(i) 
            if(hole(i)) call set(node(bn(i,j)),out_bndy) 
            call set(node(bn(i,j)),any_bndy) 
        end do 
    end do 
     
end subroutine set_ob_ab 
!----------------------------------------------------------------------
subroutine check_closest_node 
    use gb 
	implicit none     

	integer :: i, j, nskip_seg, nseg_min, nd1, nd2
    real :: tix, tiy
	
	logical, allocatable :: skip_seg(:) 
    integer, allocatable :: skip_seg_node(:,:) 

    real(dr) x1,y1,x2,y2,seg_l,seg_lmin 
     
	integer :: iopt
	character(15) :: option_list(4)
	option_list=(/	'Info',  & 
					'Skip',  & 
					'Zoom', &
					'Relax nodes' &
					/) 
     
     
    tix=(gxmax-gxmin)/50.0 
    tiy=(gymax-gymin)/40.0 
    nskip_seg=0 

    recalc_segs=.true. 
    call calc_segs 
     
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

    if(zoomed) then 
        call restore_plot 
        tix=(gxmax-gxmin)/50.0 
        tiy=(gymax-gymin)/40.0 
    else 
        call do_screen_plot 
    endif 

    seg_loop: do while (nskip_seg <= nseg)  
 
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
		!
		nd1=seg_node(nseg_min,1) 
		nd2=seg_node(nseg_min,2) 
		call draw_node(nd1,blue,sn_sz) 
		call draw_node(nd2,yellow,sn_sz) 

		iopt=1
		do
			call vmenu(option_list,4,nwx,nwy,'Closest node','closest_nd.mnu',iopt) !fred help file out of date
			select case(iopt)
			case (99)  ! user escaped from menu
				exit seg_loop
			case (1)
				call show_worst(nd1,nd2,seg_lmin) 
			case (2) 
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
				exit
			case (3) 
				call zoom_worst(nd1,tix,tiy) 
				call do_screen_plot 
				call draw_node(nd1,blue,sn_sz) 
				call draw_node(nd2,yellow,sn_sz) 
			case (4) 
			    call tog_n_clr
  	            call n_toggle(nd1)
  	            call n_toggle(nd2)
		        call relax_ch_n
				call do_screen_plot 
			end select
		end do	 
	
	end do seg_loop
    
    if(zoomed) then 
        call restore_plot 
        tix=(gxmax-gxmin)/50.0 
        tiy=(gymax-gymin)/40.0 
        call do_screen_plot 
    endif 
     
    deallocate(skip_seg,skip_seg_node)	 
     
end subroutine check_closest_node                                                   
!----------------------------------------------------------------------
subroutine check_el_area 
    use gb 
	implicit none     

	integer :: i, i1, i2, i3
	real :: small, det

    character*80 label1 
    logical :: bad_element 
    real(dr) :: bb(3) 
     
    small=1.e-37 
    have_grid=.true. 
     
    bad_element=.false. 

    call mess_laf 
    call IWinOpen(nwx,nwy,60,8) 

    call IWinOutCentre(2,  & 
    'Checking for zero or negative area elements') 
    !  search for bad elements
    do  i=1,ne                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
        i1=in(i,1) 
        i2=in(i,2) 
        i3=in(i,3) 
        bb(1) = y(i2)-y(i3) 
        bb(2) = y(i3)-y(i1) 
        bb(3) = y(i1)-y(i2) 
        det=(bb(1)*x(i1)+bb(2)*x(i2)+bb(3)*x(i3))/2. 
        if (det.le.0.) then 
            write(label1,10) i 
            10        format('Element ',i8,' has zero or negative area') 
            write(98,'(a)') label1 
            bad_element=.true. 
            !rgm          have_grid=.false.
        endif 
    end do 
     
    if(bad_element) then 
        call IWinOutCentre(4,  & 
        'Some elements have zero or negative area, see file:') 
        call IWinOutCentre(5,cur_prefix(:flen)//'.chk') 
    else 
        call IWinOutCentre(4,'No zero or negative area elements') 
    endif 
     
    call IWinOutCentre(7,'Press any key to continue') 
    call key_pause 
    call IWinClose(1) 
     
    call IWinClose(1) 

end subroutine check_el_area                                                        
!----------------------------------------------------------------------
subroutine new_seg_el(n1,n2,l1,l2) 
    use gb 
	implicit none 
	
	integer :: i, n1, n2, l1, l2   

    !     Searches segments for the one with nodes n1 n2 and
    !     then substitutes element l1 for l2 in seg_el.
     
    do i=1,nseg 
		if(seg_node(i,1).eq.n1 .and. seg_node(i,2).eq.n2 .or.  & 
		seg_node(i,1).eq.n2 .and. seg_node(i,2).eq.n1) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
			if(seg_el(i,1).eq.l2) then 
				seg_el(i,1)=l1 
			endif 
			if(seg_el(i,2).eq.l2) then 
				seg_el(i,2)=l1 
			endif 
		endif 
	end do
     
end subroutine new_seg_el                                                           
!----------------------------------------------------------------------
subroutine raw_grid 
    use gb 
	implicit none 
     
    recalc_segs=.true. 
    call calc_segs 
    have_grid=.true. 
    call set_ob_ab 
    !      call do_screen_plot
    call calc_bandwidth 

end subroutine raw_grid                                                             
