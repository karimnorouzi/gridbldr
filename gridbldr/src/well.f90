!----------------------------------------------------------------------
subroutine wells_menu
	use gb
	implicit none

	integer :: iopt
	character(30) :: option_list(2)
	option_list=(/	'Show potential well locations',  &
					'Make wells' &
				/)


	iopt=1
	do
		call vmenu(option_list,2,nwx,nwy,'Wells','rivers.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call show_wells
		case (2) 
			call read_wells
			call make_wells
			call refine_wells
		endselect
	end do

	close(98)

end subroutine wells_menu
!----------------------------------------------------------------------
subroutine show_wells
	use gb
	implicit none

	integer :: nde
	real(dr) :: xm,ym

	integer :: nfil, ifil
    character(80) :: file_list(maxfil) 

	nfil=maxfil
	call IOsDirName(curdir)
	call iosdirentrytype('fd')
	call iosdirlist(curdir,'*.wel',file_list,nfil) !fred .wel assumed well coords extension

	if(nfil.le.0) then
		call range_error('File error','No well coord (.wel) files exist',' ')
		abort=.true.
		return
	endif
      
    ! present a menu with the well file names
	call scrl_menu(file_list,nfil,nwx,nwy,'Well files ','wel.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
		cur_wel_file=file_list(ifil)

		open(98,file=cur_wel_file,status='old',form='formatted')
		call message(' Reading file '//cur_wel_file//'Please wait ')

		! Determine number of wells 
		call IGrColourN(yellow)
		nwells=0
		read(98,*) well_esize
		count_wells_loop: do
			read(98,*,iostat=status) xm,ym
			if(status /= 0) exit count_wells_loop 
			call find_node(xm,ym,nde)
			call IGrMoveTo(sngl(xm),sngl(ym))
			call IGrColourN(yellow)
			!if(check(node(nde),any_bndy) .or. check(node(nde),well)) then
			if(check(node(nde),well)) then
				call IGrLineTo(sngl(x(nde)),sngl(y(nde)))
				call draw_node(nde,yellow,sn_sz)
			else
				call IGrLineTo(sngl(x(nde)),sngl(y(nde)))
				call draw_node(nde,blue,sn_sz)  
			endif
		end do count_wells_loop 


		close(98)
		call IWinClose(1)
	end select

end subroutine show_wells
!----------------------------------------------------------------------
subroutine read_wells
	use gb
	implicit none

	integer :: nde, len
	real(dr) :: xm,ym
	logical :: a_reject_well = .false.

	integer :: nfil, ifil
    character(80) :: file_list(maxfil) 

	nfil=maxfil
	call IOsDirName(curdir)
	call iosdirentrytype('fd')
	call iosdirlist(curdir,'*.wel',file_list,nfil) !fred .wel assumed well coords extension

	if(nfil.le.0) then
		call range_error('File error','No well coord (.wel) files exist',' ')
		abort=.true.
		return
	endif
      
    ! present a menu with the well file names
	call scrl_menu(file_list,nfil,nwx,nwy,'Well files ','wel.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
		cur_wel_file=file_list(ifil)

		if(allocated(xw)) then
			deallocate(xw,yw,well_nde)
		endif
		allocate(xw(maxwelln),yw(maxwelln),well_nde(maxwelln),stat=ialloc)
		call check_alloc(ialloc,'Well arrays')


		open(98,file=cur_wel_file,status='old',form='formatted')
		call message(' Reading file '//cur_wel_file//'Please wait ')

		!   Determine number of wells 
		nwells=0
		read(98,*) well_esize
		count_wells_loop: do
			read(98,*,iostat=status) xm,ym
			if(status /= 0) exit count_wells_loop 
			call find_node(xm,ym,nde)
			!if(check(node(nde),any_bndy) .or. check(node(nde),well)) then
			if(check(node(nde),well)) then
				if(.not. a_reject_well) then
					len=len_trim(cur_wel_file)
					open(97,file=cur_wel_file(:len)//'.rejects',status='unknown')
					write(97,*) 'Well#     X       Y        node'
					a_reject_well=.true.
				endif
				write(97,*) xm,ym,nde
			else
				nwells=nwells+1
				xw(nwells)=xm
				yw(nwells)=ym
				well_nde(nwells)=nde
			endif
		end do count_wells_loop 


		close(98)
		call IWinClose(1)

		if(a_reject_well) then
			call message(' See '//cur_wel_file(:len)//'.rejects')
			call key_pause
			close(97)
			call IWinClose(1)
		endif
	end select

end subroutine read_wells
!----------------------------------------------------------------------
subroutine make_wells
	use gb
	implicit none

	integer :: i, jw

	call node_connections

	do i=1,nwells      ! move and fix well nodes
	    jw=well_nde(i)
		!write(99,*) xw(i),yw(i),jw
		x(jw)=xw(i)
		y(jw)=yw(i)
		call set(node(jw),well)
	end do
	
	call relax_grid

end subroutine make_wells
!----------------------------------------------------------------------
subroutine refine_wells
	use gb
	implicit none

	integer :: i, j, l, jw, nn_old
	logical :: stop_refining
	real(dr) :: spacing


	do i=1,nwells  ! fix well node neighbours
	    jw=well_nde(i)
		do j=1,nicon(jw)
			call set(node(icon(jw,j)),well)
		end do
	end do

	nn_old=nn

	refine_loop: do

		stop_refining=.true.

		do l=1,ne   ! no elements chosen
			call clear(elem(l),chosen)
		end do


		do i=1,nwells
			jw=well_nde(i)
			call node_spacing(jw,spacing)
			if(spacing > well_esize) then
				call choose_e_connected(jw)
				stop_refining=.false.
			endif
		end do

		if(stop_refining) exit refine_loop

		call refine_chosen(.false.)
        
	end do refine_loop

	do i=nn_old+1,nn  ! fix new nodes too
		call set(node(i),well)
	end do

end	subroutine refine_wells
!----------------------------------------------------------------------
subroutine choose_e_connected(nde)
	use gb
	implicit none

	integer :: l, nde

	do l=1,ne
		if(in(l,1) == nde .or. in(l,2) == nde .or. in(l,3) == nde)		then
			call set(elem(l),chosen)
		endif
	end do

end subroutine choose_e_connected
!----------------------------------------------------------------------
subroutine node_spacing(i,spacing)
	use gb
	implicit none

	integer :: i, j
	real(dr) :: spacing, dist

	call node_connections
	spacing=0.0
	do j=1,nicon(i)
		dist=sqrt((x(i)-x(icon(i,j)))**2 + (y(i)-y(icon(i,j)))**2) 
		spacing=spacing+dist
	end do

	spacing=spacing/nicon(i)

end subroutine node_spacing


