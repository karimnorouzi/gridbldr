!----------------------------------------------------------------------
subroutine hydrograph_menu
	use gb
	implicit none

	integer :: iopt
	character(10) :: option_list(4)
	option_list=(/	'Add ',	& 
					'Undo ',	& 
					'Get ',	& 
					'Save ' &
				/) 

	do_hyd=.true.
	call plot_hyd

	iopt=1
	do
		call vmenu(option_list,4,nwx,nwy,'Hydrograph','hydrograph.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call tog_n_clr_hidden
			call tog_n_line
			call add_hydrograph
			call plot_hyd
		case (2)
  			label_hyd(nnhyd:nnhyd)=' '
  			nnlist_hyd(nnhyd:nnhyd)=0
			hydlist(nnhyd:nnhyd,:)=0
			nicon_hyd(nnhyd:nnhyd,:)=0
			icon_hyd(nnhyd:nnhyd,:,:)=0
			nnhyd=nnhyd-1
			call do_screen_plot
		case (3) 
			call read_hydrograph
			call do_screen_plot
		case (4) 
			call save_hydrograph
		endselect
	end do

end subroutine hydrograph_menu
!----------------------------------------------------------------------
subroutine add_hydrograph
	use gb
	implicit none

    integer :: j, n1, ii, nc
	real(dr) :: xus, yus, x1, y1, xds, yds, re, phi, phi2


	if(.not. allocated(hydlist)) then
		allocate(label_hyd(maxfil), &
				 nnlist_hyd(maxfil), &
				 hydlist(maxfil,maxnhyd), &
				 nicon_hyd(maxfil,maxnhyd), &
				 icon_hyd(maxfil,maxnhyd,maxhydcon),stat=ialloc)
        label_hyd=' ' 
		nnlist_hyd=0
		hydlist=0
		nicon_hyd=0
		icon_hyd=0
		call check_alloc(ialloc,'Hydrograph arrays')
	end if


    nnhyd=nnhyd+1 
	call get_pname('Hydrograph label ',label_hyd(nnhyd))
	nnlist_hyd(nnhyd)=nnlist    ! # of nodes in this hydrograph
	do j=1,nnlist
		hydlist(nnhyd,j)=nlist(j)     ! add it to list
    end do

	do j=1,nnlist				! find contributing nodes for segments connected to node j
	    n1=nlist(j)
	    if(j == 1) then
			x1=x(nlist(j))			! current node 
			y1=y(nlist(j))			! current node 
			xds=x(nlist(j+1))        ! downlist node 
			yds=y(nlist(j+1))        ! downlist node 
			re=-.5
			xus=x1*(1.0-re)+xds*re
			yus=y1*(1.0-re)+yds*re
        else if(j > 1 .and. j < nnlist) then
			xus=x(nlist(j-1))        ! uplist node 
			yus=y(nlist(j-1))        ! uplist node 
			x1=x(nlist(j))			! current node 
			y1=y(nlist(j))			! current node 
			xds=x(nlist(j+1))        ! downlist node 
			yds=y(nlist(j+1))        ! downlist node 
        else
			xus=x(nlist(j-1))        ! uplist node 
			yus=y(nlist(j-1))        ! uplist node 
			x1=x(nlist(j))			! current node 
			y1=y(nlist(j))			! current node 
			re=1.5
			xds=xus*(1.0-re)+x1*re
			yds=yus*(1.0-re)+y1*re
        endif
        call int_angle(xus,yus,x1,y1,xds,yds,phi)

		do ii=1,nicon(n1)	! loop over nodes connected to node n1
			nc=icon(n1,ii)	! node nc is connected to n1
			if(.not. check(node(nc),chosen)) then ! node nc is not in the hydrograph list so check 
	            call int_angle(xus,yus,x1,y1,x(nc),y(nc),phi2)
	            if(phi-phi2 < 0.0) then 
					nicon_hyd(nnhyd,j)=nicon_hyd(nnhyd,j)+1  ! bump counter 	
					icon_hyd(nnhyd,j,nicon_hyd(nnhyd,j))=nc  ! add nc to list contributing to node n1 	
				end if
			end if    
		end do
	end do

end subroutine add_hydrograph
!----------------------------------------------------------------------
subroutine convert_hyd_ascii
	use gb
	implicit none

	integer :: k, itrunc, len
	integer :: nfil
    character(80) :: file_list(maxfil) 

	nfil=maxfil
	call IOsDirName(curdir)
	call iosdirentrytype('fd')
	call iosdirlist(curdir,cur_prefix(:flen)//'.hydrograph.'//'*',file_list,nfil)

	if(nfil.le.0) return

	itrunc=index(file_list(1),'.hydrograph.')

	do k=1,nfil
		len=len_trim(file_list(k))
		cur_hyd_name=file_list(k)(itrunc+12:)
		ofile=cur_prefix(:flen)//'.ascii_hydrograph.'//cur_hyd_name
		call IOsCopyFile(file_list(k)(:len),ofile)
	end do

end subroutine convert_hyd_ascii
!----------------------------------------------------------------------
subroutine read_hydrograph
	use gb
	implicit none

	integer :: i, j, k, itrunc
	integer :: nfil, ifil

    character(80) :: file_list(maxfil) 
	character(80), allocatable :: prefix_list(:)

	nfil=maxfil
	call IOsDirName(curdir)
	call iosdirentrytype('fd')
	call iosdirlist(curdir,cur_prefix(:flen)//'.hydrograph.'//'*',file_list,nfil)

	if(nfil.le.0) then
		call range_error('File error','No hydrograph files exist',' ')
		abort=.true.
		return
	endif

	allocate(prefix_list(nfil),stat=ialloc)
	call check_alloc(ialloc,'Hydrograph prefix_list array')
	itrunc=index(file_list(1),'.hydrograph.')
	do i=1,nfil
		prefix_list(i)=file_list(i)(itrunc+12:)
	end do

    ! present a menu with the hydrograph prefixes
	call scrl_menu(prefix_list,nfil,nwx,nwy,'Hydrograph files ','hydrograph.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
		cur_hyd_name=file_list(ifil)(itrunc+12:)
		open(8,file=file_list(ifil),form='formatted')
		read(8,'(a)') cur_hyd_name
		hydrograph_do: do
			read(8,*,iostat=status) nnhyd
			if(status /= 0) exit hydrograph_do

			!     deallocate existing hydrograph arrays
			if(allocated(hydlist)) then
				deallocate(label_hyd,nnlist_hyd,hydlist,nicon_hyd,icon_hyd)
			endif
			allocate(label_hyd(maxfil), &
					 nnlist_hyd(maxfil), &       ! fred should really be nnhyd but for now avoid problems if adding hydrographs later
					 hydlist(maxfil,maxnhyd), &
					 nicon_hyd(maxfil,maxnhyd), &
					 icon_hyd(maxfil,maxnhyd,maxhydcon),stat=ialloc)
			call check_alloc(ialloc,'Hydrograph arrays')
			label_hyd=' '
			nnlist_hyd=0
			hydlist=0
			nicon_hyd=0
			icon_hyd=0

			do i=1,nnhyd
				read(8,'(a)') label_hyd(i)
				read(8,*) nnlist_hyd(i)
				do j=1,nnlist_hyd(i)
					read(8,*) hydlist(i,j),nicon_hyd(i,j)
					do k=1,nicon_hyd(i,j)
						read(8,*) icon_hyd(i,j,k)
					end do
				end do
			end do
		end do hydrograph_do
		close(8)
	end select

end subroutine read_hydrograph
!----------------------------------------------------------------------
subroutine save_hydrograph
	use gb
	implicit none

	integer :: i, j, k, len

	abort=.false.

	do 
		call get_pname('Hydrograph file prefix ',cur_hyd_name)
		if(abort) return

		len=len_trim(cur_hyd_name)
		ofile=cur_prefix(:flen)//'.hydrograph.'//cur_hyd_name(:len)

		inquire(file=ofile,exist=file_exists)

		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if
	end do

	CALL message(' Saving '//ofile)
	open(9,file=ofile,status='unknown',form='formatted')
	write(9,'(a)') cur_hyd_name
	write(9,*) nnhyd
	do i=1,nnhyd
		len=IActualLength(label_hyd(i))
		write(9,'(a)') label_hyd(i)(1:len)
		write(9,*) nnlist_hyd(i)
		do j=1,nnlist_hyd(i)
			write(9,*) hydlist(i,j),nicon_hyd(i,j)
			do k=1,nicon_hyd(i,j)
				write(9,*) icon_hyd(i,j,k)
            end do
		end do
	end do

	close(9)
	call IWinClose(1)

end subroutine save_hydrograph
!----------------------------------------------------------------------
subroutine plot_hyd
	use gb
	implicit none

	integer :: i, j, k, len
	real :: x1, y1, x2, y2

	logical, allocatable :: n_done(:)

	allocate(n_done(nn),stat=ialloc)
	call check_alloc(ialloc,'plot_hyd work array')

	call IGrCharJustify('L')
	call IGrCharRotate(0.0)

	if(nnhyd > 0) then 
		do i=1,nnhyd
			do j=1,nnlist_hyd(i)
				if(j == 1) then     ! hydrograph label
					call IGrColourN(white)
					call IGrCharJustify('L')
					call IGrCharSize(cx*1.0,cy*1.0)
					len=IActualLength(label_hyd(i))
					if(len.ne.0) call IGrCharOut(sngl(x(hydlist(i,j))),sngl(y(hydlist(i,j))),label_hyd(i)(1:len))
				end if
				call draw_node(hydlist(i,j),yellow,sn_sz)
				x1=x(hydlist(i,j))
				y1=y(hydlist(i,j))
				do k=1,nicon_hyd(i,j)
					call draw_node(icon_hyd(i,j,k),cyan,sn_sz)
					x2=x(icon_hyd(i,j,k))
					y2=y(icon_hyd(i,j,k))
					call IGrMoveTo(x2,y2)
					call IGrLineTo((x2+x1)/2.,(y2+y1)/2.)
				end do
			end do
		end do
	endif
	deallocate(n_done)

end subroutine plot_hyd

