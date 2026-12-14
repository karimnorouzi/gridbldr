!----------------------------------------------------------------------
subroutine segments_menu 
    use gb 
	implicit none

	integer :: inopt, my_IMenuTwo
    logical :: same 

	integer :: iopt
	character(10) :: option_list(4)
	option_list=(/	'Info', &
					'Pick', &
					'Split mesh', &
					'Xtras' &
				/) 
     
    call calc_segs 
     
    same=.true. 
    do_sprps=.true. 
    do_pname=.true. 

	iopt=1
	do
		call vmenu(option_list,4,nwx,nwy,'Segments','segs.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			inopt=my_IMenuTwo('Mouse','Keyboard','Input how? ',1,1) 
			if(inopt.eq.1) then 
				call show_seg_mouse 
			else 
				call show_seg_keyboard 
			endif 
		case (2) 
			call p_seg_menu 
		case (3)  
			call split_mesh 
		case (4)  
			call seg_xtras_menu 
		endselect
	end do

    do_sprps=.false. 
    do_pname=.false. 

end subroutine segments_menu                                                        
!----------------------------------------------------------------------
subroutine seg_xtras_menu 
    use gb 
	implicit none

	integer :: iopt
	character(25) :: option_list(1)
	option_list=(/	'Make chosen nodes' &
				/) 
     
	iopt=1
	do
		call vmenu(option_list,1,nwx,nwy,'Miscellaneous segments','sxtra.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call seg2_cnodes 
		endselect
	end do

    do_sprps=.false. 
    do_pname=.false. 

end subroutine seg_xtras_menu                                                       
!----------------------------------------------------------------------
subroutine p_seg_menu 
    use gb 
	implicit none

    character*50 otitle,dtitle 

	integer :: iopt
	character(15) :: option_list(11)
	option_list=(/	'Flip', &
					'Off', &
					'Segment', &
					'Rectangle', &
					'Polygon',  & 
					'Circle', &
					'Boundary', &
					'Line', &
					'Get chosen', &
					'Save chosen',  & 
					'Total length' &
				/) 

    do_chosen=.true. 
    do_segs=.true. 
    do_nodes=.false. 
    call temp_title(2,'Chosen segments',otitle) 
    call do_screen_plot 

	iopt=1
	do
		call vmenu(option_list,11,nwx,nwy,'Pick segment','spick.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call tog_s_flip 
		case (2)   
			call tog_s_clr 
		case (3)   
			call tog_s 
		case (4)   
			call tog_s_rect 
		case (5)   
			call tog_s_poly
		case (6)   
			call tog_s_circ 
		case (7)   
			call tog_s_bnd 
		case (8)   
			call tog_s_line 
		case (9)   
			call read_s_chosen 
		case (10)   
			call save_s_chosen 
		case (11)   
			call cseg_length 
		endselect
	end do

    do_chosen=.false. 
    call temp_title(2,otitle,dtitle) 

end subroutine p_seg_menu                                                           
!----------------------------------------------------------------------
subroutine split_mesh 
    use gb 
	implicit none

    integer :: i, j, k, l, npoly 
    logical :: in_poly 
    real(dr) :: xpoly(1000),ypoly(1000) 
    real(dr) :: x1, y1, x2, y2, ytest , xc, yc

	integer :: ncount, n1, n2  

	! split mesh (i.e. cutoff wall) along continuous line of chosen segments

	! check that there is only one line of chosen segments at least 2 segments long
	! if this is true, then there will be only two node endpoints 
	call tog_n_clr_hidden
	ncount=0
	do i=1,nseg
        if(check(seg_is(i),chosen)) then 
			ncount=ncount+1
			call toggle(node(seg_node(i,1)),chosen) 
			call toggle(node(seg_node(i,2)),chosen) 
		endif
	end do

	if(ncount < 2) then
		call warn_wait('Must choose at least 2 contiguous segments')
		return
	endif

	! count end nodes
	ncount=0
	do i=1,nn
        if(check(node(i),chosen)) then 
			ncount=ncount+1
		endif
	end do

	if(ncount > 2) then
		call warn_wait('More than one set of contiguous segments chosen')
		return
	endif

	! create a list (polygon) of the ordered seg_nodes 
	do i=1,nnlist
		xpoly(i)=x(nlist(i))
		ypoly(i)=y(nlist(i))
		call draw_node(nlist(i),yellow,sn_sz)
	end do
	npoly=nnlist

	! extend the first two points to intersect box containing domain
	x1=xpoly(2)
	y1=ypoly(2)
	x2=xpoly(1)
	y2=ypoly(1)

	if(x2<x1) then ! project back to xmin
		ytest=(y2-y1)/(x2-x1)*(xmin-x1)+y1
		call find_node(xmin,ytest,n1) 

	else ! project to xmax
		ytest=(y2-y1)/(x2-x1)*(xmax-x1)+y1
		call find_node(xmax,ytest,n1) 
	endif

	! extend the last two points to intersect box containing domain
	x1=xpoly(nnlist-1)
	y1=ypoly(nnlist-1)
	x2=xpoly(nnlist)
	y2=ypoly(nnlist)

	if(x2<x1) then ! project back to xmin
		ytest=(y2-y1)/(x2-x1)*(xmin-x1)+y1
		call find_node(xmin,ytest,n2) 

	else ! project to xmax
		ytest=(y2-y1)/(x2-x1)*(xmax-x1)+y1
		call find_node(xmax,ytest,n2) 
	endif

	do i=1,onbn
		if(obn(i)==n2) then  ! found n2 on ob
			call draw_node(obn(i),yellow,sn_sz) 
			npoly=npoly+1
			xpoly(npoly)=x(obn(i))
			ypoly(npoly)=y(obn(i))
			do j=i,onbn
				call draw_node(obn(j),yellow,sn_sz)
				npoly=npoly+1
				xpoly(npoly)=x(obn(j))
				ypoly(npoly)=y(obn(j))
				if(obn(j)==n1) exit  ! found n1 on ob
			end do
		endif
	end do	 

	call key_pause

	do i=1,ne  ! choose elements inside polygon
        call clear(elem(i),chosen) 
		call find_centroid(i,xc,yc) 
		if(in_poly(npoly,xpoly,ypoly,xc,yc)) then
            call set(elem(i),chosen) 
		endif 
	end do

	do i=1,nnlist  ! loop over cutoff wall nodes
		call new_node(nn,x(nlist(i)),y(nlist(i)))
		do l=1,ne  ! find elements having a node in nlist inside poly and change node list
			do k=1,3
				if(in(l,k)==nlist(i)) then
					if(check(elem(l),chosen)) then 
						in(l,k)=nn 

						! temporarily shrink new node into element
						!call find_centroid(l,xc,yc) 
						!x(nn)=0.2*xc+0.8*x(nlist(i)) 
						!y(nn)=0.2*yc+0.8*y(nlist(i)) 


					endif 
				endif
			end do
		end do
	end do	

end subroutine split_mesh                                                          
!----------------------------------------------------------------------
subroutine convert_sch_ascii 
    use gb 
	implicit none

	integer :: k, itrunc, len
	integer :: nfil
    character(80) :: file_list(maxfil) 
	     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.schos.'//'*',file_list,nfil) 
     
    if(nfil.le.0) return 
     
    itrunc=index(file_list(1),'.schos.') 
     
    do k=1,nfil 
        len=len_trim(file_list(k)) 
        call read_sch_file(file_list(k)(:len),.true.) 
         
        cur_sch_name=file_list(k)(itrunc+7:) 
        ofile=cur_prefix(:flen)//'.ascii_schos.'//cur_sch_name 
        call save_sch_file_ascii(ofile) 
    end do 
     

end subroutine convert_sch_ascii                                                    
!----------------------------------------------------------------------
subroutine read_s_chosen 
    use gb 
	implicit none
	     
	integer :: i, itrunc
	integer :: nfil, ifil, ifil_old
    character(80) :: file_list(maxfil) 
    character(80), allocatable :: prefix_list(:) 
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,cur_prefix(:flen)//'.schos.'//'*',file_list,nfil) 
     
    if(nfil.le.0) then 
        call range_error('File error',  & 
        'No chosen segment files exist',' ') 
        abort=.true. 
        return 
    endif 
     
    allocate(prefix_list(nfil),stat=ialloc) 
    call check_alloc(ialloc,'schos prefix_list array') 
    itrunc=index(file_list(1),'.schos.') 
    do i=1,nfil 
        prefix_list(i)=file_list(i)(itrunc+7:) 
    end do 
  
    ifil_old=ifil 
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Chosen segment files ','schosen.rd',ifil) 
	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		ifil=ifil_old 
	case default
		cur_sch_name=file_list(ifil)(itrunc+7:) 
		call read_sch_file(file_list(ifil),.false.) 
    end select
     
    deallocate(prefix_list) 
     
end subroutine read_s_chosen                                                        
!----------------------------------------------------------------------
subroutine read_sch_file(ifile,quiet) 
    use gb 
	implicit none
	     
	integer :: i, ityp2, my_IMenuTwo
    character(*) :: ifile 
	logical :: quiet
     
    logical,allocatable :: togon(:) 
    allocate(togon(nseg),stat=ialloc) 
    call check_alloc(ialloc,'Chosen segment arrays') 
     
    open(9,file=ifile,status='unknown',form='unformatted') 
    read(9,iostat=status) cur_sch_name 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read header, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif

    read(9,iostat=status) (togon(i),i=1,nseg)
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read chosen segment data, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif
	
	if(quiet) then
		do i=1,nseg
			call clear(seg_is(i),chosen) 
			if(togon(i)) then 
				call set(seg_is(i),chosen) 
			endif 
		end do 
	else
		ityp2=my_IMenuTwo('Replace','Toggle','Treat chosen segment set how? ',1,1) 
		if(ityp2.eq.1) then 
			do i=1,nseg 
				call clear(seg_is(i),chosen) 
				if(togon(i)) then 
					call set(seg_is(i),chosen) 
				endif 
			end do 
			call do_screen_plot 
		else if(ityp2.eq.2) then 
			do i=1,nseg 
				if(togon(i)) then 
					call s_toggle(i) 
				endif 
			end do 
		endif 
	endif
     
    close(9) 
    deallocate(togon) 

end subroutine read_sch_file                                                        
!----------------------------------------------------------------------
subroutine read_sch_file_ascii(ifile) 
    use gb 
	implicit none
	     
	integer :: i, ityp2, my_IMenuTwo
    character(*) :: ifile 
     
    logical,allocatable :: togon(:) 
    allocate(togon(nseg),stat=ialloc) 
    call check_alloc(ialloc,'Chosen segment arrays') 
     
    open(9,file=ifile,status='unknown',form='unformatted') 
    read(9,'(a)',iostat=status) cur_sch_name 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read header, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif

    read(9,*,iostat=status) (togon(i),i=1,nseg) 
	if(status /= 0) then 
		call range_error('FILE READ ERROR:','Cannot read chosen segment data, file:',ifile) 
		close(9) 
		deallocate(togon) 
		return
	endif
	
	
	ityp2=my_IMenuTwo('Replace','Toggle','Treat chosen segment set how? ',1,1) 
	if(ityp2.eq.1) then 
		do i=1,nseg 
			call clear(seg_is(i),chosen) 
			if(togon(i)) then 
				call set(seg_is(i),chosen) 
			endif 
		end do 
		call do_screen_plot 
	else if(ityp2.eq.2) then 
		do i=1,nseg 
			if(togon(i)) then 
				call s_toggle(i) 
			endif 
		end do 
	endif 
     
    close(9) 
    deallocate(togon) 

end subroutine read_sch_file_ascii                                                  
!----------------------------------------------------------------------
subroutine save_s_chosen 
    use gb 
	implicit none

	integer :: i, len
    
    abort=.false. 
    do
		call get_pname('Chosen segment file prefix ',cur_sch_name) 
		if(abort) return 
     
		len=len_trim(cur_sch_name) 
		ofile=cur_prefix(:flen)//'.schos.'//cur_sch_name(:len) 
     
		inquire(file=ofile,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	end do

    CALL message(' Saving '//ofile) 
    open(9,file=ofile,status='unknown',form='unformatted') 
    write(9) cur_sch_name 
    write(9) (check(seg_is(i),chosen),i=1,nseg) 
    close(9) 
    call IWinClose(1) 

end subroutine save_s_chosen                                                        
!----------------------------------------------------------------------
subroutine save_sch_file_ascii(filename) 
    use gb 
	implicit none

	integer :: i
	     
    character(*) :: filename 
     
    open(9,file=filename,status='unknown',form='formatted') 
    write(9,'(a)') cur_sch_name 
    write(9,*) (check(seg_is(i),chosen),i=1,nseg) 
    close(9) 

end subroutine save_sch_file_ascii                                                  


!----------------------------------------------------------------------
function cputime() 
	use machine_constants
	implicit none
     
    real(dr) ::    cputime 
    integer*2 :: hrs, mins, secs, hsecs 
     
    !! watcom (pc) function call
     
    call gettim (hrs,mins,secs,hsecs) 
     
    cputime = dfloat(hrs)*60.0d0*60.0d0  + dfloat(mins)*60.0d0 +  & 
    dfloat(secs) + dfloat(hsecs)/100.0d0 ! seconds

end function cputime                                                                
!----------------------------------------------------------------------
subroutine tog_s_line 
    use gb 
	implicit none

	integer :: i, j, node1, node2, ncount, ntest, keep_node
	real(dr) :: x1, y1, x2, y2, dwork, dkeep, dtest  

    do i=1,maxint 
        nlist(i)=0 
    enddo 
     
    !     Get connections
    call node_connections 
    !
    abort=.false. 
    call pick_node(node1) 
    if(abort) return 
    call draw_node(node1,blue,sn_sz) 
    call pick_node(node2) 
    if(abort) then 
        if(check(node(node1),chosen)) then 
            call draw_node(node1,yellow,sn_sz) 
        else 
            call draw_node(node1,pale_grey,sn_sz) 
        endif 
        return 
    endif 
    call n_toggle(node1) 
     
    x1=x(node1) 
    y1=y(node1) 
    x2=x(node2) 
    y2=y(node2) 
    dwork=sqrt((x1-x2)**2+(y1-y2)**2) 
     
    !     Loop over nodes connected to node1
    ncount=1 
    nlist(ncount)=node1 
	do
		dkeep=1.e20 
		do j=1,nicon(node1) 
			ntest=icon(node1,j) 
			dtest=sqrt((x(ntest)-x2)**2+(y(ntest)-y2)**2) 
			if(dtest.lt.dkeep) then 
				keep_node=ntest 
				dkeep=dtest 
			endif 
		end do 
     
		call n_toggle(keep_node) 
        do j=1,nseg
			if (node1.eq.seg_node(j,2) .and.  keep_node.eq.seg_node(j,1) .or.  & 
					node1.eq.seg_node(j,1) .and.  keep_node.eq.seg_node(j,2)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
				call s_toggle(j) 
				exit
			endif 
		end do

		node1=keep_node 
		ncount=ncount+1 
		nlist(ncount)=node1 
		if(node1 == node2) exit 
	end do

    nnlist=ncount 

end subroutine tog_s_line                                                           
!----------------------------------------------------------------------
subroutine cseg_length 
    use gb 
	implicit none

	integer :: i, nch_seg
    character(80) :: label1 
	real :: sum_length
	real(dr) :: xl, yl
     
    sum_length=0.0 
    nch_seg=0
    do i=1,nseg 
        if(check(seg_is(i),chosen)) then 
            xl=x(seg_node(i,1))-x(seg_node(i,2)) 
            yl=y(seg_node(i,1))-y(seg_node(i,2)) 
            sum_length=sum_length+ sqrt(xl**2+yl**2) 
            nch_seg=nch_seg+1 
        endif 
    end do 
     
    write(label1,2) sum_length,nch_seg 
    2     format(' Chosen length is ',1pe15.5,' in ',i7,' segments') 
    call mess_wait(Label1) 

end subroutine cseg_length                                                          
!----------------------------------------------------------------------
subroutine show_s_chosen 
    use gb 
	implicit none

	integer :: i

    do i=1,nseg 
        call draw_seg(i,ncol_el) 
    end do 
    do i=1,nseg 
        if(check(seg_is(i),chosen)) then 
            call draw_seg(i,yellow) 
        endif 
    end do 

end subroutine show_s_chosen                                                        
!----------------------------------------------------------------------
subroutine draw_seg(i,ncol) 
    use gb 
	implicit none

	integer :: i, ncol
	real :: sunit
    !real(dr) :: xc,yc 
     
    call IGrFillPattern(4,0,0) 
    sunit=(gxmax-gxmin)/100.0 
    call IMouseCursorHide 
    call IGrColourN(ncol) 
    call IGrMoveTo(sngl(x(seg_node(i,1))),sngl(y(seg_node(i,1)))) 
    call IGrLineTo(sngl(x(seg_node(i,2))),sngl(y(seg_node(i,2)))) 
    !xc=(x(seg_node(i,1))+x(seg_node(i,2)))/2.0d0 
    !yc=(y(seg_node(i,1))+y(seg_node(i,2)))/2.0d0 
    !call IGrCircle(sngl(xc),sngl(yc),sunit*sn_sz) 
    call IMouseCursorShow 

end subroutine draw_seg                                                             
!----------------------------------------------------------------------
subroutine tog_s_all 
    use gb 
	implicit none

	integer :: i

    do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        call s_toggle(i) 
    end do 

end subroutine tog_s_all                                                            
!----------------------------------------------------------------------
subroutine s_toggle(i) 
    use gb 
	implicit none

    integer :: i

    select case (pick_mode) 
    case(toggle_it) 
        call toggle(seg_is(i),chosen) 
         
    case(turn_it_off) 
        call clear(seg_is(i),chosen) 
         
    case(turn_it_on) 
        call set(seg_is(i),chosen) 
    end select 


    call toggle(seg_is(i),chosen) 



    if(check(seg_is(i),chosen)) then 
        call draw_seg(i,yellow) 
    else 
        call draw_seg(i,pale_grey) 
    endif 

end subroutine s_toggle                                                             
!----------------------------------------------------------------------
subroutine tog_s_flip 
    use gb 
	implicit none

	integer :: i

	do i=1,nseg
		call toggle(seg_is(i),chosen) 
		if(check(seg_is(i),chosen)) then 
			call draw_seg(i,yellow) 
		else 
			call draw_seg(i,pale_grey) 
		endif 
	end do

end subroutine tog_s_flip                                                            
!----------------------------------------------------------------------
subroutine tog_s_clr 
    use gb 
	implicit none

	integer :: i

    do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        if(check(seg_is(i),chosen)) then 
            call clear(seg_is(i),chosen) 
            call draw_seg(i,pale_grey) 
        endif 
    end do 

end subroutine tog_s_clr                                                            
!----------------------------------------------------------------------
subroutine tog_s 
    use gb 
	implicit none

	integer :: i

    do
		call pick_seg(i)     
		if(abort) exit 

        if (i.gt.0) then 
            call s_toggle(i) 
        endif 

    end do 

end subroutine tog_s                                                                
!----------------------------------------------------------------------
subroutine pick_seg(p_seg) 
    use gb 
	implicit none

	integer :: i, p_seg 
    logical :: right 
	real :: dist_min
    real(dr) :: xm, ym, xsm, ysm, f1 

    abort=.false. 
    call mouse_show_read(xm,ym,right,'spick.mse') 
    if(right) then 
        abort=.true. 
        return 
    endif 

    dist_min=1.0e20 
    do i=1,nseg 
		xsm=(x(seg_node(i,1))+x(seg_node(i,2)))/2. 
		ysm=(y(seg_node(i,1))+y(seg_node(i,2)))/2. 
		if(plan_view)then 
			f1=sqrt((xm-xsm)**2+(ym-ysm)**2) 
		else 
			f1=sqrt((xm-xsm)**2+((ym-ysm)*xy_ratio)**2) 
		endif 
		if(f1.lt.dist_min) then 
			p_seg=i 
			dist_min=f1 
		endif 
	end do

end subroutine pick_seg                                                             
!----------------------------------------------------------------------
subroutine tog_s_rect 
    use gb 
	implicit none

   	integer :: i, j, n, p
    logical :: right 
	real :: bxr(5), byr(5), f 
    real(dr) :: xm, ym, xm2, ym2 
    real(dr) :: xc, yc 

    do
		call rubber_box(xm,ym,xm2,ym2,right,'srect.mse') 
		if(right) exit
		 
        bxr(1)=xm 
        byr(1)=ym 
        bxr(2)=xm 
        byr(2)=ym2 
        bxr(3)=xm2 
        byr(3)=ym2 
        bxr(4)=xm2 
        byr(4)=ym 
        bxr(5)=xm 
        byr(5)=ym 
        do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
            xc=(x(seg_node(i,1))+x(seg_node(i,2)))/2. 
            yc=(y(seg_node(i,1))+y(seg_node(i,2)))/2. 
            p=0 
            n=0 
            do  j=1,4                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        
                f=(yc-byr(j))*(bxr(j+1)-bxr(j))  & 
                -(xc-bxr(j))*(byr(j+1)-byr(j)) 
                if (f.lt.0.0) then 
                    p=p+1 
                else 
                    n=n+1 
                endif 
            end do 
            if (p.eq.0) then 
                call s_toggle(i) 
            endif 
        end do 

    end do

end subroutine tog_s_rect                                                           
!----------------------------------------------------------------------
subroutine tog_s_poly 
    use gb 
	implicit none
	     
    integer :: i, j, npoly 
    logical :: in_poly 
    logical :: right 
    real(dr) :: bxr(1000),byr(1000) 
    real(dr) :: xc, yc, test 

	test=(gxmax-gxmin)/100.0 

	do
		npoly=0
		
		! get start point
		call mouse_show_read(bxr(1),byr(1),right,'spoly.mse') 
		if(right) return

		i=2
		do
			call rubber_line(bxr(i-1),byr(i-1),bxr(i),byr(i),right,'spoly.mse') 
			call IGrPlotMode('E') 
			! Plot result from rubber line
			call IGrMoveTo(sngl(bxr(i-1)),sngl(byr(i-1))) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(bxr(i)),sngl(byr(i))) 
			if(right) then 
				do  j=1,i-1	! Clear the polyline from the screen                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  
					call IGrMoveTo(sngl(bxr(j)),sngl(byr(j))) 
					call IMouseCursorHide 
					call IGrLineTo(sngl(bxr(j+1)),sngl(byr(j+1))) 
					call IGrPoint(sngl(bxr(j)),sngl(byr(j))) 
				end do 
				call IGrPlotMode('N') 
				return
			else
				if(abs(bxr(i)-bxr(1)) < test .and. abs(byr(i)-byr(1)) < test) then  ! close to start point
					exit
				endif
				npoly=i
			endif 
			i=i+1
		end do

		npoly=npoly+1
        
		if(npoly > 2) then
			! Clear the polygon from the screen
			do  i=1,npoly-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
				call IGrMoveTo(sngl(bxr(i)),sngl(byr(i))) 
				call IMouseCursorHide 
				call IGrLineTo(sngl(bxr(i+1)),sngl(byr(i+1))) 
				call IGrPoint(sngl(bxr(i)),sngl(byr(i))) 
			end do 

			bxr(npoly)=bxr(1)
			byr(npoly)=byr(1)

			call IGrPlotMode('N') 
			do  i=1,nseg                         
				xc=(x(seg_node(i,1))+x(seg_node(i,2)))/2. 
				yc=(y(seg_node(i,1))+y(seg_node(i,2)))/2. 
				if(in_poly(npoly,bxr,byr,xc,yc)) then
					call s_toggle(i) 
				endif 
			end do 
		endif
		call IGrPlotMode('N') 

	end do

end subroutine tog_s_poly                                                           
!----------------------------------------------------------------------
subroutine tog_s_circ 
    use gb 
	implicit none

    integer :: i
    logical :: right 
	real :: r, dist
    real(dr) :: xm, ym, xm2, ym2 
    real(dr) :: xc, yc 

    do
		call rubber_circle(xm,ym,xm2,ym2,r,right,'scirc.mse') 
		if(right) exit
		 
        do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
            xc=(x(seg_node(i,1))+x(seg_node(i,2)))/2. 
            yc=(y(seg_node(i,1))+y(seg_node(i,2)))/2. 
            if(plan_view)then 
                dist=sqrt((xm-xc)**2+(ym-yc)**2) 
            else 
                dist=sqrt((xm-xc)**2+((ym-yc)*xy_ratio)**2) 
            endif 
            if (dist.LT.r) then 
                call s_toggle(i) 
            endif 
        end do 

    end do

end subroutine tog_s_circ                                                           
!----------------------------------------------------------------------
subroutine tog_s_bnd 
    use gb 
	implicit none
     
    integer :: i, narea, istrt, iend, ns

    call pick_s_bseg(narea,istrt,iend) 
    if(abort) return 
     
    !     Toggle the appropriate segments
    i=istrt 
    do 
		ns=bs(narea,i) 
		call toggle(seg_is(ns),chosen) 
		if(check(seg_is(ns),chosen)) then 
			call draw_seg(ns,yellow) 
		else 
			call draw_seg(ns,pale_grey) 
		endif 
		i=i+1 
		if(i.gt.nbs(narea)) i=1 
		if(i == iend) exit
	end do

    call toggle(seg_is(bs(narea,iend)),chosen) 
    if(check(seg_is(bs(narea,iend)),chosen)) then 
        call draw_seg(bs(narea,iend),yellow) 
    else 
        call draw_seg(bs(narea,iend),pale_grey) 
    endif 

end subroutine tog_s_bnd                                                            
!----------------------------------------------------------------------
subroutine pick_s_bseg(narea,istrt,iend) 
    use gb 
	implicit none

    integer :: i, j, nstrt, nend, narea, istrt, iend, istrt_dum 
    logical :: found_start, found_end, first_time 

    abort=.false. 
    call pick_abseg(nstrt,'seg_strt.mse') 
    if(abort) return 
    call draw_seg(nstrt,blue) 
    call pick_abseg(nend,'seg_end.mse') 
    if(abort) then 
        if(check(seg_is(nstrt),chosen)) then 
            call draw_seg(nstrt,yellow) 
        else 
            call draw_seg(nstrt,pale_grey) 
        endif 
        return 
    endif 
    call draw_seg(nend,blue) 

    !     search boundary segments for start and end
    do narea=1,area ! fred must do outer boundary separately
		found_start=.false. 
		found_end=.false. 
		first_time=.true. 

		do i=1,nbs(narea)
			if(bs(narea,i).eq.nstrt) then 
				found_start=.true. 
				istrt=i 
			endif 
			if(bs(narea,i).eq.nend) then 
				found_end=.true. 
				iend=i 
			endif 
		end do 

		if(found_start .and. found_end) then 
			if(istrt.lt.iend) then 
				do j=istrt,iend 
					call draw_seg(bs(narea,j),blue) 
				enddo 
				if(yesno('Correct segments? ',1)) then 
					exit 
				else 
					do j=istrt,iend 
						if(check(seg_is(bs(narea,j)),chosen)) then 
							call draw_seg(bs(narea,j),yellow) 
						else 
							call draw_seg(bs(narea,j),pale_grey) 
						endif 
					enddo 
					do j=iend,nbs(narea) 
						call draw_seg(bs(narea,j),blue) 
					enddo 
					do j=1,istrt 
						call draw_seg(bs(narea,j),blue) 
					enddo 
					if(yesno('Correct segments? ',1)) then 
						istrt_dum=istrt 
						istrt=iend 
						iend=istrt_dum 
						exit 
					endif 
					do j=iend,nbs(narea) 
						if(check(seg_is(bs(narea,j)),chosen)) then 
							call draw_seg(bs(narea,j),yellow) 
						else 
							call draw_seg(bs(narea,j),pale_grey) 
						endif 
					enddo 
					do j=1,istrt 
						if(check(seg_is(bs(narea,j)),chosen)) then 
							call draw_seg(bs(narea,j),yellow) 
						else 
							call draw_seg(bs(narea,j),pale_grey) 
						endif 
					enddo 
				endif 
			else 
				do j=istrt,nbs(narea) 
					call draw_seg(bs(narea,j),blue) 
				enddo 
				do j=1,iend 
					call draw_seg(bs(narea,j),blue) 
				enddo 
				if(yesno('Correct segments? ',1)) then 
					exit 
				else 
					do j=istrt,nbs(narea) 
						if(check(seg_is(bs(narea,j)),chosen)) then 
							call draw_seg(bs(narea,j),yellow) 
						else 
							call draw_seg(bs(narea,j),pale_grey) 
						endif 
					enddo 
					do j=1,iend 
						if(check(seg_is(bs(narea,j)),chosen)) then 
							call draw_seg(bs(narea,j),yellow) 
						else 
							call draw_seg(bs(narea,j),pale_grey) 
						endif 
					enddo 
					do j=iend,istrt 
						call draw_seg(bs(narea,j),blue) 
					enddo 
					if(yesno('Correct segments? ',1)) then 
						istrt_dum=istrt 
						istrt=iend 
						iend=istrt_dum 
						exit 
					endif 
					do j=iend,istrt 
						if(check(seg_is(bs(narea,j)),chosen)) then 
							call draw_seg(bs(narea,j),yellow) 
						else 
							call draw_seg(bs(narea,j),pale_grey) 
						endif 
					enddo 
				endif 
			endif 
		endif 
	end do
    !abort=.true. 
     
    if(check(seg_is(nstrt),chosen)) then 
        call draw_seg(nstrt,yellow) 
    else 
        call draw_seg(nstrt,pale_grey) 
    endif 
    if(check(seg_is(nend),chosen)) then 
        call draw_seg(nend,yellow) 
    else 
        call draw_seg(nend,pale_grey) 
    endif 

end subroutine pick_s_bseg                                                          
!----------------------------------------------------------------------
subroutine pick_abseg(p_seg,mhelp) 
    use gb 
	implicit none

    integer :: i, p_seg
	character*(*) mhelp 
    logical :: right
	real dist_min 
    real(dr) :: xm, ym, xc, yc, f1 
    !
    call mouse_show_read(xm,ym,right,mhelp) 
    if(right) then 
        abort=.true. 
        return 
    endif 
    dist_min=1.0e20 
    do  i=1,nseg                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
        if(check(seg_is(i),any_bndy)) then 
            xc=(x(seg_node(i,1))+x(seg_node(i,2)))/2. 
            yc=(y(seg_node(i,1))+y(seg_node(i,2)))/2. 
            if(plan_view)then 
                f1=sqrt((xm-xc)**2+((ym-yc))**2) 
            else 
                f1=sqrt((xm-xc)**2+((ym-yc)*xy_ratio)**2) 
            endif 
            if(f1.lt.dist_min) then 
                p_seg=i 
                dist_min=f1 
            endif 
        endif 
    end do 

end subroutine pick_abseg                                                           
!----------------------------------------------------------------------
subroutine plot_segnm 
    use gb 
	implicit none

    integer :: i, nstrt
    character(5) :: n_seg 
	real :: xm, ym
     
    call IGrColourN(ncol_segnm) 
    call IGrCharJustify('c') 
    call IGrCharSize(cx*propl_sz,cy*propl_sz) 
    do i=1,nseg 
        call IntegerToString(i,n_seg,'(i5)') 
        nstrt=ILocateChar(n_seg) 
        xm=(x(seg_node(i,1))+x(seg_node(i,2)))/2.0 
        ym=(y(seg_node(i,1))+y(seg_node(i,2)))/2.0 
        call IGrCharOut(xm,ym,n_seg(nstrt:)) 
    enddo 

end subroutine plot_segnm                                                           
!----------------------------------------------------------------------
subroutine show_seg_mouse 
    use gb 
	implicit none

	integer :: n_sg

    call InPopup('ON') 
    call IGrCharSize(.4,.4) 
    do
		call pick_seg(n_sg) 
		if(abort) exit 
    
		if (n_sg.gt.0) then 
			call show_segment(n_sg) 
		endif 
		call IGrPlotMode('N') 
		call IWinClose(1) 
    end do 

end subroutine show_seg_mouse                                                       
!----------------------------------------------------------------------
subroutine show_segment(l) 
    use gb 
	implicit none

	integer :: l, i1, i2

    call draw_seg(l,yellow) 
    call mess_laf 
    call IWinOpen(999,1,48,9) 
    call IWinOutStringXY(2,1,'SEGMENT:') 
    call IWinOutIntegerXY(10,1,l,5) 
    call IWinOutStringXY(15,1,' in Elements ') 
    call IWinOutIntegerXY(28,1,seg_el(l,1),6) 
    call IWinOutIntegerXY(36,1,seg_el(l,2),6) 
    i1=seg_node(l,1) 
    i2=seg_node(l,2) 
    call IWinOutStringXY(2,2,'Node #        X-coord         Y-coord ') 
    call IWinOutIntegerXY(2,3,i1,5) 
    call IWinOutDoubleXY(8,3,x(i1),frmt(nfrmt_gen)) 
    call IWinOutDoubleXY(28,3,y(i1),frmt(nfrmt_gen)) 

    call IWinOutIntegerXY(2,4,i2,5) 
    call IWinOutDoubleXY(8,4,x(i2),frmt(nfrmt_gen)) 
    call IWinOutDoubleXY(28,4,y(i2),frmt(nfrmt_gen)) 
     
    if(check(seg_is(l),any_bndy)) then 
        call IWinOutStringXY(2,6,'Boundary segment ') 
    else 
        call IWinOutStringXY(2,6,'                 ') 
    endif 
     
    nfrmt_sp=3 ! crgm
     
    call IWinOutCentre(8,'Press any key to continue') 
    call key_pause 

end subroutine show_segment                                                         
!----------------------------------------------------------------------
subroutine show_seg_keyboard 
    use gb 
	implicit none
	save n_sg

	integer :: n_sg
    
    call InPopup('on') 
    call IGrCharSize(.4,.4) 
    do 
        call seg_input(n_sg) 
        if(abort) exit 
         
        call show_segment(n_sg) 
         
        call IGrPlotMode('N') 
        call IWinClose(1) 
    end do 

end subroutine show_seg_keyboard                                                    
!----------------------------------------------------------------------
subroutine seg_input(n_sg) 
    use gb 
	implicit none

	integer :: n_sg

    integer :: kexit
	external segnum_form_chk 

    abort=.false. 
    call form_laf 

    !     Define a new form by reading it from a file
    call IWinOpen(nwx,nwy,54,7) 
    call IFormLoad('w',formdir(:frmlen)//'segnum.ifd',-1) 

    !     Display the form and set the initial default values and
    !     field to first one
    call IFormPutInteger(501,n_sg) 
    call IFormShow 
    ifinit = 501 

    !     Allow the user to edit the form
    do
        call IFormEditUser(ifinit,ifexit,segnum_form_chk)

        kexit=InfoInput(55)

        select case (kexit)
        case (help)
            call do_help('seg_num.edt')
            ifinit = ifexit
        case (escape)
            ifexit = 0
            abort=.true.
            call IWinClose(1)
            return
        case default
			call IWinClose(1) 
			call IFormGetInteger(501,n_sg) 
            exit
        end select
    end do

end subroutine seg_input                                                            
!----------------------------------------------------------------------
subroutine segnum_form_chk(ifield,iexitk) 
    use gb 
	implicit none

	integer :: ifield, iexitk, n_sg

    select case (ifield)
    case (501) 
        call IFormGetInteger(501,n_sg) 
        if(InfoError(1).eq.32) then 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(n_sg.lt.1) then 
            call warn_wait  & 
            ('Segment number < 1 ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,1) 
        else if(n_sg.gt.nseg) then 
            call warn_wait  & 
            ('Segment number > nseg ... will reset') 
            iexitk=0 
            ifield=501 
            call IFormPutInteger(501,nseg) 
        endif 
    end select 

end subroutine segnum_form_chk                                                      
!----------------------------------------------------------------------
subroutine calc_segs 
    use gb 
	implicit none

    integer :: i, j, n2, l1, l2

    logical,  allocatable :: seg_started(:) ! y overlay coordinate
    logical,  allocatable :: node_done(:) 
     
    if(.not. recalc_segs) return 
     
     
    allocate(seg_started(nn*2),node_done(nn),stat=ialloc) 
    call check_alloc(ialloc,'Calc_seg work arrays') 
    node_done=.false. 
     
    !     Form the list of unique line segments.  Each line segment has two
    !     nodes in seg_node(seg #,1:2)
    !     If seg_el(i,2) is equal to zero, the segment is on the outer
    !     boundary and this info can be used to flag outer boundary faces
    !     later.
     
     
    call node_connections 
     
    nseg=0 
    seg_node(:,:)=0 
    seg_el(:,:)=0 
    seg_started(:)=.false. 
     
    call gb_message('Calculating segment information...') 
     
    !     form segment arrays
    do i=1,nn 
        do j=1,nicon(i) ! loop over node connections
            n2=icon(i,j) 
            if(n2.gt.i) then 
                l1=eicon(i,j,1) 
                l2=eicon(i,j,2) 
                call new_segment(nseg,i,n2,0,0,l1,l2) 
            end if 
        enddo 
        call gb_progress(int(real(i)/real(nn)*100)) 
         
    enddo 

	call gb_message_close
     
    call make_bnd_segs 
     
    recalc_segs=.false. 
    deallocate(seg_started,node_done) 
     

end subroutine calc_segs                                                            
!----------------------------------------------------------------------
subroutine make_bnd_segs 
    use gb 
	implicit none

    integer :: i, j, k, n1, n2
    logical :: found 

    !     Search boundary node lists to form ordered sets of boundary segments
    !     bs(i,j) stores segment number j of area i, nbs(i) stores number of
    !     boundary segments in area i.
    call gb_message('Area boundary lists...') 
    do i=1,area ! area loop
        nbs(i)=0 
        do k=0,nbn(i) ! boundary node loop
            n1=bn(i,k) 
            n2=bn(i,k+1) 

            found=.false. 
            do j=1,nseg
				if (n1.eq.seg_node(j,2) .and.  n2.eq.seg_node(j,1) .or.  & 
						n1.eq.seg_node(j,1) .and.  n2.eq.seg_node(j,2)) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
					found=.true. 
					nbs(i)=nbs(i)+1 
					bs(i,nbs(i))=j 
					call set(seg_is(j),any_bndy) 
					exit
				endif 
			end do
        enddo 
        call gb_progress(int(real(i)/real(area)*100)) 
    enddo 
	call gb_message_close

end subroutine make_bnd_segs                                                        
!----------------------------------------------------------------------
subroutine seg2_cnodes 
    use gb 
	implicit none
     
    integer :: i

    do i=1,nseg 
        if(check(seg_is(i),chosen)) then 
            call set(node(seg_node(i,1)),chosen) 
            call set(node(seg_node(i,2)),chosen) 
        endif 
    enddo 

end subroutine seg2_cnodes                                                          
