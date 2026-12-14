!----------------------------------------------------------------------
subroutine gb_message(string)
	use gb
	implicit none

	character*(*) :: string


    call IWinOpen(1,999,50,1)
    call IWinOutStringXY(1,1,string)

	open(10,file='gb_message.out',form='formatted',status='unknown')
	write(10,'(a)') string
	write(10,'(a,i10)') '% done ',0

end subroutine gb_message
!----------------------------------------------------------------------
subroutine gb_progress(nprog)
	use gb
	implicit none

	integer :: nprog

    call IWinOutIntegerXY(41,1,nprog,3)
    call IWinOutStringXY(44,1,'%')

	backspace(10)
	write(10,'(a,i10)') '% done ',nprog

end subroutine gb_progress
!----------------------------------------------------------------------
subroutine gb_message_close
	use gb
	implicit none

	call IWinClose(1)
	close(10)

end subroutine gb_message_close
!----------------------------------------------------------------------
subroutine save_gendat
	use gb
	implicit none

	integer :: i,j

	call get_prefix
	if(abort) return

	open(8,file=cur_prefix(:flen)//'.gen',form='formatted')
	call message(' saving file '//cur_prefix(:flen)//'.gen...'//'Please wait ')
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
	call IWinClose(1)
	saved=.true.

end subroutine save_gendat
!----------------------------------------------------------------------
subroutine read_gendat_for_size
	use gb
	implicit none

	integer :: i
	integer :: nn_, narea_, onbn_, odum, nbn_max_, ierror
	real(dr) :: xdum, ydum

	ext='.gen'
	call get_oldfile
	if(abort) return

	open(8,file=cur_prefix(:flen)//'.gen',status='old',form='formatted')
	read(8,'(a)') title(1)
	read(8,*) nn_,narea_
	read(8,*) plan_view_file
	read(8,*) xmin,xmax,ymin,ymax
	read(8,*) scr_ratio
	read(8,*) segl_user

	do i=1,nn_
		read(8,*) xdum,ydum
	end do

	read(8,*) onbn_
	read(8,*) (odum,i=0,onbn_)


	read(8,*) nbn_max_

	close(8)

	call gb_init(nn_, narea_, onbn_, nbn_max_, ierror)

end subroutine read_gendat_for_size
!----------------------------------------------------------------------
subroutine gb_init(nn_, narea_, onbn_, nbn_max_, ierror)
	use gb
	implicit none

	integer :: nn_, narea_, onbn_, nbn_max_
	integer :: ierror


	ierror=0

	nn_in = nn_
	area_in = narea_
	nbn_in_max = nbn_max_
	onbn_in = onbn_
	allocate (x_in(nn_in),y_in(nn_in), stat=ialloc)
    if(ialloc.ne.0) then
        ierror=1
		return
    endif

	allocate (obn_in(0:onbn_in), stat=ialloc)
    if(ialloc.ne.0) then
        ierror=1
		return
    endif

	allocate (bn_in(area_in,0:nbn_in_max), &
		elength_in(area_in), y_elength_in(area_in), &
		stretch_factor_in(area_in), ndrop_rate_in(area_in), &
		hole_in(area_in),nbn_in(area_in), stat=ialloc)
    if(ialloc.ne.0) then
        ierror=1
		return
    endif

	allocate(xw(1),yw(1), stat=ialloc)  ! fred do this properly!
    if(ialloc.ne.0) then
        ierror=1
		return
    endif

end subroutine gb_init
!----------------------------------------------------------------------
subroutine gb_exit
	use gb
	implicit none

	!ierror=0

	nn_cur=0

	nn_in = 0
	if(allocated(x_in)) deallocate (x_in,y_in)

	onbn_in = 0
	if(allocated(obn_in))deallocate (obn_in)

	area_in = 0
	nbn_in_max = 0
	if(allocated(bn_in))deallocate (bn_in, hole_in, elength_in, y_elength_in, stretch_factor_in, ndrop_rate_in, nbn_in)

	nwells = 0
	if(allocated(xw))deallocate (xw, yw)

	nn=0	
	if(allocated(x))deallocate (x, y)
	if(allocated(node)) deallocate(node)
	if(allocated(bc_1))	deallocate(bc_1,bc_2,bc_3)
	
	onbn = 0					
	if(allocated(obn))deallocate (obn)

	area = 0		
	if(allocated(nbn)) deallocate(nbn,bn,hole,elength, y_elength, stretch_factor, ndrop_rate)
	if(allocated(area_is)) deallocate(area_is)
	if(allocated(plot_area)) deallocate(plot_area, nbs, bs)


	ne=0			
	if(allocated(in))deallocate(in,el_area)
	if(allocated(elem)) deallocate(elem)
	if(allocated(nprop)) deallocate(nprop, stderr, drift, residual)

	if(allocated(plot_area)) deallocate(plot_area)
	
	if(allocated(seg_node)) deallocate(seg_node,seg_el, seg_area, seg_is)

	if(allocated(nsg)) deallocate(nsg,nct,al,ae,usne,usnl,xcut,ycut,xi,yi,rc,rs)

end subroutine gb_exit
!----------------------------------------------------------------------
subroutine read_gendat
	use gb
	implicit none

	integer :: i,j


	open(8,file=cur_prefix(:flen)//'.gen',status='old',form='formatted')
	read(8,'(a)') title(1)
	read(8,*) nn_in,area_in
	read(8,*) plan_view_file
	read(8,*) xmin,xmax,ymin,ymax
	read(8,*) scr_ratio
	read(8,*) segl_user

	do i=1,nn_in
		read(8,*) x_in(i),y_in(i)
	end do

	read(8,*) onbn_in
	read(8,*) (obn_in(i),i=0,onbn_in)


	read(8,*) nbn_in_max

	do i=1,area_in
		if (plan_view_file) then
			read(8,*) elength_in(i)
		else
			read(8,*) elength_in(i), y_elength_in(i)
		endif
		read(8,*) stretch_factor_in(i)
		read(8,*) ndrop_rate_in(i)
		read(8,*) hole_in(i)
		read(8,*) nbn_in(i)
		read(8,*) (bn_in(i,j),j=0,nbn_in(i))
	end do

	close(8)

end subroutine read_gendat
!----------------------------------------------------------------------
subroutine import_dig_file(verbose)
	use gb
	implicit none

	integer :: i, ichk
	real(dr) :: xc,yc,xstop,ystop
	logical :: verbose


    if(verbose)  then
		ext='.dig' 
		call get_oldfile 
		if(abort) return 
	endif


	open(8,file=cur_prefix(:flen)//'.dig',status='old', form='formatted')


    if(verbose) call message(' Reading file '//cur_prefix(:flen)//'.dig...'//'Please wait ') 


	read(8,10) title(1)
	10    format(a)
	read(8,*) plan_view
	read(8,*) xstop,ystop

	!  Read outer boundary and end with -ve coordinate
	nn=0

	outer: do 
		read(8,*) xc,yc 
		if(abs(xc-xstop).le.1.e-5) exit 

		if(nn.gt.1) then 
			do ichk=1,nn 
				if(abs(x(ichk)-xc).le.1.e-20 .and. abs(y(ichk)-yc).le.1.e-20) then                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 
!					write(99,*) 'ichk ',ichk,x(ichk),y(ichk) 
					cycle outer
				endif 
			end do 
		endif 
     
		call new_node(nn,xc,yc) 
		call set(node(nn),out_bndy) 
		call set(node(nn),any_bndy) 
		call set(node(nn),b_2nd_type) 
    
	end do outer

	call set_ob_dir


	! Set up outer boundary node list
	onbn=nn
	call reallocate_outer_boundary_arrays(onbn)
	obn(0)=nn
	do i=1,nn
		obn(i)=i
	end do

	! Copy outer boundary to area 1
	area=1
	nbn(area)=onbn
	call reallocate_boundary_arrays(area,nbn(area))
	do i=0,nbn(area)
		bn(area,i)=obn(i)
	end do
	hole(1)=.false.
	plot_area(1)=.true.

	call plot_defaults
	elength(:)=(gxmax-gxmin)/50.
	y_elength(:)=(gymax-gymin)/50.
	scr_ratio=elength(1)/y_elength(1)
	call do_screen_plot

    !  Read cut boundary and end with xstop
    outer2: do
		ncut=0 
		do
			read(8,*,iostat=status) xc,yc 
			if(status /= 0) exit outer2
			if(abs(xc-xstop).gt.1.e-5) then 
				ncut=ncut+1 
				call reallocate_cut_arrays(ncut) 
				xcut(ncut)=xc 
				ycut(ncut)=yc 
				cycle
			else
				exit	 
			endif 
		end do
		!      call key_pause
		call add_cut
	end do outer2

    if(verbose) call IWinClose(1) 


	close(8)

    call reallocate_element_arrays(nn)  ! so nprop is allocated and can be used in gen_edit, node info option 

end subroutine import_dig_file
