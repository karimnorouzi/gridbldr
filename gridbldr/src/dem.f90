!----------------------------------------------------------------------
subroutine raster_menu 
    use gb 
	implicit none

	integer :: iopt
    character(40) :: option_list(14)
	option_list=(/	'Read raster .ASC',  & 
					'Read raster .E00',  & 
					'Create raster by Krigeing field data',  & 
					'Relax raster',  & 
					'Trim raster to grid',  & 
					'Save raster',  & 
					'Kill raster',  & 
					'NPROP from raster',  & 
					'chosen NPROP from raster',  & 
					'EPROP from raster',  & 
					'chosen EPROP from raster',  & 
					'Overlay to TECPLOT from raster',  & 
					'Field data to TECPLOT from raster', &
					'Show raster' &
				 /) 
     
	iopt=1
	do
		call vmenu(option_list,14,nwx,nwy,'Raster','dem.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1)
			call read_raster
		case (2) 
			call read_e00
		case (3) 
			call create_raster 
		case (4) 
			call relax_raster 
		case (5) 
			call trim_raster_to_grid 
		case (6) 
			call save_raster 
		case (7) 
			deallocate(demx,demy,elev) 
			have_raster=.false. 
		case (8) 
			call raster2nprop 
		case (9) 
			call raster2nprop_ch 
		case (10) 
			call raster2eprop 
		case (11) 
			call raster2eprop_ch 
		case (12) 
			call raster2ovr2tecplot 
		case (13) 
			call raster2fld2tecplot 
		case (14) 
			call show_raster 
		end select 
    end do

end subroutine raster_menu                                                          
!----------------------------------------------------------------------
subroutine read_raster 
    use gb 
	implicit none

	integer :: i, j, k, lpos
    integer :: ifil, nfil             
    character(80) :: file_list(maxfil) 

    character*80 line
    real :: min_elev, max_elev 

	have_raster=.false.
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,'*.asc',file_list,nfil) !fred .fld assumed field data extension
    if(nfil <= 0) return
	 
    !       present a menu with the asc file names
	call scrl_menu(file_list,nfil,nwx,nwy,'Raster files ','dem.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
		cur_dem_file=file_list(ifil) 
		cur_dem_name=cur_dem_file 

		open(12,file=cur_dem_file,form='formatted') 
     
		call IWinOpen(nwx,nwy,50,25) 
     
		call IWinOutStringXY(2,1,'Read raster from file '//cur_dem_file) 
     
		read(12,'(a)') line 
		call lcase(line) 
		lpos=index(line,'ncols')+5 
		read(line(lpos:),*) nxdem 
		call IWinOutStringXY(2,3,'# columns:') 
		call IWinOutIntegerXY(13,3,nxdem,10) 
     
		read(12,'(a)') line 
		call lcase(line) 
		lpos=index(line,'nrows')+5 
		read(line(lpos:),*) nydem 
		call IWinOutStringXY(2,4,'# rows:') 
		call IWinOutIntegerXY(13,4,nydem,10) 
     
		read(12,'(a)') line 
		call lcase(line) 
		lpos=index(line,'xllcorner')+9 
		read(line(lpos:),*) dxmin 
		call IWinOutStringXY(2,6,'xllcorner:') 
		call IWinOutDoubleXY(13,6,dxmin,frmt(nfrmt_gen)) 
     
		read(12,'(a)') line 
		call lcase(line) 
		lpos=index(line,'yllcorner')+9 
		read(line(lpos:),*) dymin 
		call IWinOutStringXY(2,7,'yllcorner:') 
		call IWinOutDoubleXY(13,7,dymin,frmt(nfrmt_gen)) 
     
		read(12,'(a)') line 
		call lcase(line) 
		lpos=index(line,'cellsize')+8 
		read(line(lpos:),*) xspc 
		yspc=xspc 
		call IWinOutStringXY(2,9,'cell size:') 
		call IWinOutRealXY(13,9,xspc,frmt(nfrmt_gen)) 
     
		read(12,'(a)') line 
		call lcase(line) 
		lpos=index(line,'nodata_value')+12 
		read(line(lpos:),*) vmiss 
		call IWinOutStringXY(2,11,'Missing value:') 
		call IWinOutDoubleXY(13,11,vmiss,frmt(nfrmt_gen)) 
     
		call IWinOutStringXY(2,13,'Allocating arrays...') 
		if(allocated(demx)) deallocate(demx,demy,elev) 
		allocate(demx(nxdem),demy(nydem),elev(nxdem,nydem),stat=ialloc) 
		call check_alloc(ialloc,'Raster arrays') 
     
     
		call IWinOutStringXY(2,13,'Allocating arrays...done') 
     
		demx(1)=dxmin
		do i=2,nxdem 
			demx(i)=demx(i-1)+xspc 
		end do 
 
		demy(1)=dymin
		do i=2,nydem 
			demy(i)=demy(i-1)+yspc 
		end do 
     
		call IWinOutStringXY(2,15,'Reading raster...') 
		!        read(12,'(5e14.7)') ((elev(j,k),j=1,nxdem),k=nydem,1,-1)
		read(12,*) ((elev(j,k),j=1,nxdem),k=nydem,1,-1) 
     
		call IWinOutStringXY(2,15,'Reading raster...done') 
     
		call IWinOutStringXY(2,17,'Computing range...') 
		min_elev=1.e20 
		max_elev=-1.e20 
		do j=1,nxdem 
			do k=1,nydem 
				if(elev(j,k) /= vmiss) then 
					if(elev(j,k) > max_elev) max_elev=elev(j,k) 
					if(elev(j,k) < min_elev) min_elev=elev(j,k) 
				endif 
			end do 
		end do 
		call IWinOutStringXY(2,17,'Computing range...done') 
     
		call IWinOutStringXY(2,19,'Minimum value:') 
		call IWinOutRealXY(13,19,min_elev,frmt(nfrmt_gen)) 
		call IWinOutStringXY(2,20,'Maximum value:') 
		call IWinOutRealXY(13,20,max_elev,frmt(nfrmt_gen)) 
     
     
		call IWinOutStringXY(2,23,'Press enter to continue...') 
		call key_pause 
     
		call IWinClose(1) 
  
		close(12) 

		have_raster=.true.
	end select

end subroutine read_raster 
!----------------------------------------------------------------------
subroutine save_raster 
    use gb 
	implicit none

	integer :: j, k

	if(.not. have_raster) return 

    abort=.false. 
    
	do
		call get_pname('Raster file name',cur_dem_file) 
		if(abort) return 
     
		inquire(file=cur_dem_file,exist=file_exists) 
     
		if(file_exists) then
			if(yesno(' File exists...overwrite? ',2)) exit 
		else
			exit
		end if

	end do
     
    CALL message(' Saving '//cur_dem_file) 
    open(8,file=cur_dem_file,form='formatted') 
    write(8,'(a,i10)') 'ncols ',nxdem 
    write(8,'(a,i10)') 'nrows ',nydem 
    write(8,'(a,e14.7)') 'xllcorner ',dxmin 
    write(8,'(a,e14.7)') 'yllcorner ',dymin 
    write(8,'(a,e14.7)') 'cellsize ',xspc 
    write(8,'(a,e14.7)') 'nodata_value ',vmiss 
    write(8,'(5(1x,e14.7))') ((elev(j,k),j=1,nxdem),k=nydem,1,-1) 
    close(8) 
    call IWinClose(1) 

end subroutine save_raster                                                          
!----------------------------------------------------------------------
subroutine read_raster_header 
    use gb 
	implicit none

	integer :: i, lpos
    integer :: ifil, nfil             
    character(80) :: file_list(maxfil) 

    character*80 line

	have_raster=.false.
     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,'*.asc',file_list,nfil) !fred .fld assumed field data extension

    if(nfil <= 0) return
	 
    !       present a menu with the asc file names
	call scrl_menu(file_list,nfil,nwx,nwy,'Raster files ','dem.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
        cur_dem_file=file_list(ifil) 
         
         
        open(12,file=cur_dem_file,form='formatted') 
         
        read(12,'(a)') line 
        call lcase(line) 
        lpos=index(line,'ncols')+5 
        read(line(lpos:),*) nxdem 
         
        read(12,'(a)') line 
        call lcase(line) 
        lpos=index(line,'nrows')+5 
        read(line(lpos:),*) nydem 
         
        read(12,'(a)') line 
        call lcase(line) 
        lpos=index(line,'xllcorner')+9 
        read(line(lpos:),*) dxmin 
         
        read(12,'(a)') line 
        call lcase(line) 
        lpos=index(line,'yllcorner')+9 
        read(line(lpos:),*) dymin 
         
        read(12,'(a)') line 
        call lcase(line) 
        lpos=index(line,'cellsize')+8 
        read(line(lpos:),*) xspc 
        yspc=xspc 
         
        read(12,'(a)') line 
        call lcase(line) 
        lpos=index(line,'nodata_value')+12 
        read(line(lpos:),*) vmiss 
         
        if(allocated(demx)) deallocate(demx,demy,elev) 
        allocate(demx(nxdem),demy(nydem),elev(nxdem,nydem),stat=ialloc) 
        call check_alloc(ialloc,'Raster arrays') 
         
        demx(1)=dxmin 
        do i=2,nxdem 
            demx(i)=demx(i-1)+xspc 
        end do 
         
        demy(1)=dymin 
        do i=2,nydem 
            demy(i)=demy(i-1)+yspc 
        end do 
         
        call IWinClose(1) 
         
        close(12) 

		have_raster=.true.
         
    end select
	 
end subroutine read_raster_header                                                   
!----------------------------------------------------------------------
subroutine relax_raster 
    use gb 
	implicit none

	integer :: i, j, n_avg
	real :: elev_avg

	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

     
    do i=1,nxdem 
        do j=1,nydem 
            elev_avg=0.0 
            n_avg=0 
			if(elev(i,j) /= vmiss) then 
				if(i > 1) then 
					if(j > 1) then
						if(elev(i-1,j-1) /= vmiss) then 
							elev_avg=elev_avg+elev(i-1,j-1) 
							n_avg=n_avg+1
						endif	 
					endif 

					if(elev(i-1,j) /= vmiss) then 
						elev_avg=elev_avg+elev(i-1,j) 
						n_avg=n_avg+1
					endif
						 
					if(j < nydem) then 
						if(elev(i-1,j+1) /= vmiss) then 
							elev_avg=elev_avg+elev(i-1,j+1) 
							n_avg=n_avg+1 
						endif
					endif 
				endif 
             
				if(j > 1) then 
					if(elev(i,j-1) /= vmiss) then 
						elev_avg=elev_avg+elev(i,j-1) 
						n_avg=n_avg+1 
					endif
				endif 

				elev_avg=elev_avg+elev(i,j) 
				n_avg=n_avg+1 

				if(j < nydem) then 
					if(elev(i,j+1) /= vmiss) then 
						elev_avg=elev_avg+elev(i,j+1) 
						n_avg=n_avg+1 
					endif
				endif 
             
				if(i < nxdem) then 
					if(j > 1) then 
						if(elev(i+1,j-1) /= vmiss) then 
							elev_avg=elev_avg+elev(i+1,j-1) 
							n_avg=n_avg+1 
						endif
					endif 
					if(elev(i+1,j) /= vmiss) then 
						elev_avg=elev_avg+elev(i+1,j) 
						n_avg=n_avg+1 
					endif
					if(j < nydem) then 
						if(elev(i+1,j+1) /= vmiss) then 
							elev_avg=elev_avg+elev(i+1,j+1) 
							n_avg=n_avg+1 
						endif
					endif 
				endif 
				elev(i,j)=elev_avg/n_avg 
			endif
        end do 
    end do 

end subroutine relax_raster                                                         
!----------------------------------------------------------------------
subroutine trim_raster_to_grid 
    use gb 
	implicit none

	integer :: j, k, i1, i2, j1, j2, l1 

    logical foundx,foundy

	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

    ! find xmin column
    j=0 
    foundx=.false. 
    do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
        j=j+1 
        if(xmin.ge.demx(j) .and. xmin.le.demx(j+1)) then 
            foundx=.true. 
        endif 
    end do 
    if(foundx) then
		i1=j-1
	else
		i1=1
	endif

    ! find xmax column
    j=0 
    foundx=.false. 
    do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
        j=j+1 
        if(xmax.ge.demx(j) .and. xmax.le.demx(j+1)) then 
            foundx=.true. 
        endif 
    end do 
    if(foundx) then
		i2=j+1
	else
		i2=nxdem
	endif
         
    ! find ymin row
    k=0 
    foundy=.false. 
    do while ((k.lt.nydem-1) .and. (.not. foundy)) 
        k=k+1 
        if(ymin.ge.demy(k) .and. ymin.le.demy(k+1)) then 
            foundy=.true. 
        endif 
    end do 
    if(foundy) then
		j1=k-1
	else
		j1=1
	endif

         
    ! find ymax row
    k=0 
    foundy=.false. 
    do while ((k.lt.nydem-1) .and. (.not. foundy)) 
        k=k+1 
        if(ymax.ge.demy(k) .and. ymax.le.demy(k+1)) then 
            foundy=.true. 
        endif 
    end do 
    if(foundy) then
		j2=k+1
	else
		j2=nydem
	endif

         
	l1=IActualLength(cur_dem_file) 
	cur_dem_file='trimmed_'//cur_dem_file(:l1)
	
    CALL message(' Saving '//cur_dem_file) 
    open(8,file=cur_dem_file,form='formatted') 
    write(8,'(a,i10)') 'ncols ',i2-i1+1 
    write(8,'(a,i10)') 'nrows ',j2-j1+1
    write(8,'(a,e14.7)') 'xllcorner ',demx(i1) 
    write(8,'(a,e14.7)') 'yllcorner ',demy(j1) 
    write(8,'(a,e14.7)') 'cellsize ',xspc 
    write(8,'(a,e14.7)') 'nodata_value ',vmiss 
    write(8,'(5(1x,e14.7))') ((elev(j,k),j=i1,i2),k=j2,j1,-1) 
    close(8) 
    call IWinClose(1) 


     
end subroutine trim_raster_to_grid                                                         
!----------------------------------------------------------------------
subroutine raster2fld_data 
    use gb 
	implicit none

	integer :: i, j, k, len 
	real :: y1, y2, y3, y4, t, u 
    logical foundx,foundy 
     
	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 
     
     
    do i=1,ndata 
        ! find x column
        j=0 
        foundx=.false. 
        do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
            j=j+1 
            if(xd(i).ge.demx(j) .and. xd(i).le.demx(j+1)) then 
                foundx=.true. 
            endif 
        end do 
         
        ! find y row
        k=0 
        foundy=.false. 
        do while ((k.lt.nydem-1) .and. (.not. foundy)) 
            k=k+1 
            if(yd(i).ge.demy(k) .and. yd(i).le.demy(k+1)) then 
                foundy=.true. 
            endif 
        end do 
         
        if(foundx .and. foundy) then ! bi-linear interpolation
            y1=elev(j,k) 
            y2=elev(j+1,k) 
            y3=elev(j+1,k+1) 
            y4=elev(j,k+1) 
            t=(xd(i)-demx(j))/(demx(j+1)-demx(j)) 
            u=(yd(i)-demy(k))/(demy(k+1)-demy(k)) 
            zd(i)=(1.0-t)*(1.0-u)*y1+t*(1.0-u)*y2+t*u*y3+(1.0-t)*u*y4 
        else ! assign missing value
            zd(i)=vmiss 
        endif 
         
    end do 
     
    cur_fld_name=cur_dem_name 
    len=IActualLength(cur_fld_name) 
    cur_fld_file=cur_fld_name(:len)//'.fld' 

end subroutine raster2fld_data                                                      
!----------------------------------------------------------------------
subroutine raster2ovr2tecplot 
    use gb 
	implicit none

	integer :: i, j, k, len, jj, ii
	real :: y1, y2, y3, y4, t, u, zp 

    logical foundx,foundy,write_geom
    real(dr) xt(10000),yt(10000),zt(10000) 
     
	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

    ! Pick which overlay to use
    if(nnovr <= 0) call read_overlay 

    if(nnovr <= 0) return 
     
    len=len_trim(cur_ovr_name) 
    ofile=cur_prefix(:flen)//'.overlay as tecplot geometry.'//  & 
    cur_ovr_name(:len)//'.dat' 
     
    open(9,file=ofile,status='unknown',form='formatted') 
    write_geom=.false. 
    jj=0 
     
    do i=2,nnovr 
        if(abs(xo(i)-xo(1)).gt.1.e-5) then ! valid utm so add if OK
            ! find x column
            j=0 
            foundx=.false. 
            do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
                j=j+1 
                if(xo(i).ge.demx(j) .and. xo(i).le.demx(j+1)) then 
                    foundx=.true. 
                endif 
            end do 
             
            ! find y row
            k=0 
            foundy=.false. 
            do while ((k.lt.nydem-1) .and. (.not. foundy)) 
                k=k+1 
                if(yo(i).ge.demy(k) .and. yo(i).le.demy(k+1)) then 
                    foundy=.true. 
                endif 
            end do 
             
            if(foundx .and. foundy) then ! bi-linear interpolation
                y1=elev(j,k) 
                y2=elev(j+1,k) 
                y3=elev(j+1,k+1) 
                y4=elev(j,k+1) 
                t=(xo(i)-demx(j))/(demx(j+1)-demx(j)) 
                u=(yo(i)-demy(k))/(demy(k+1)-demy(k)) 
                zp=(1.0-t)*(1.0-u)*y1+t*(1.0-u)*y2+t*u*y3  & 
                + (1.0-t)*u*y4 
            else 
                zp=vmiss 
            endif 
             
            if(zp.gt.-1e10) then ! keep it
                jj=jj+1 
                xt(jj)=xo(i) 
                yt(jj)=yo(i) 
                zt(jj)=zp 
            else 
                if(jj.gt.0) write_geom=.true. 
            endif 
             
        else ! end of polyline ie. -999. -999.
            if(jj.gt.0) write_geom=.true. 
        endif 
         
        if(write_geom) then 
            write(9,*) 'GEOMETRY T=LINE' 
            write(9,*) 'F=POINT' 
            write(9,*) 'CS=GRID' 
            write(9,*) 'C=BLACK' 
            write(9,*) 'S=LOCAL' 
            write(9,*) 'MFC=""' 
            write(9,*) 'L=SOLID' 
            write(9,*) 'PL=2' 
            write(9,*) 'LT=0.8' 
            write(9,*) 'AST=PLAIN' 
            write(9,*) 'T=Line3d' 
            write(9,*) 'DT=SINGLE' 
            WRITE(9,*) '1' 
            write(9,*) jj 
            do ii=1,jj 
                write(9,*) xt(ii),yt(ii),zt(ii) 
            end do 
            jj=0 
            write_geom=.false. 
        endif 
         
    end do 
    close(9) 

end subroutine raster2ovr2tecplot                                                   
!----------------------------------------------------------------------
subroutine raster2fld2tecplot 
    use gb 
	implicit none

	integer :: i, j, k, len 
	real :: y1, y2, y3, y4, t, u
	real(dr) :: size

    logical foundx,foundy
     
	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

    ! Pick which field data to use
    if(ndata <= 0) call read_fld_values 
    
	if(ndata <= 0) return 
     
    len=len_trim(cur_fld_name) 
    ofile=cur_prefix(:flen)//'.field data as tecplot geometry.'//  & 
    cur_fld_name(:len)//'.dat' 
    open(9,file=ofile,status='unknown',form='formatted') 
     
    do i=1,ndata 
        ! find x column
        j=0 
        foundx=.false. 
        do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
            j=j+1 
            if(xd(i).ge.demx(j) .and. xd(i).le.demx(j+1)) then 
                foundx=.true. 
            endif 
        end do 
         
        ! find y row
        k=0 
        foundy=.false. 
        do while ((k.lt.nydem-1) .and. (.not. foundy)) 
            k=k+1 
            if(yd(i).ge.demy(k) .and. yd(i).le.demy(k+1)) then 
                foundy=.true. 
            endif 
        end do 
         
        if(foundx .and. foundy) then ! bi-linear interpolation
            y1=elev(j,k) 
            y2=elev(j+1,k) 
            y3=elev(j+1,k+1) 
            y4=elev(j,k+1) 
            t=(xd(i)-demx(j))/(demx(j+1)-demx(j)) 
            u=(yd(i)-demy(k))/(demy(k+1)-demy(k)) 
            zd(i)=(1.0-t)*(1.0-u)*y1+t*(1.0-u)*y2+t*u*y3  & 
            + (1.0-t)*u*y4 
        else 
            zd(i)=vmiss 
        endif 
        write(9,*) 'GEOMETRY' 
        write(9,*) 'F=POINT' 
        write(9,*) 'CS=GRID' 
        write(9,*) 'C=BLACK' 
        write(9,*) 'S=LOCAL' 
        write(9,*) 'X=',xd(i),', Y=',yd(i),', Z=',zd(i) 
        write(9,*) 'MFC=""' 
        write(9,*) 'L=SOLID' 
        write(9,*) 'PL=2' 
        write(9,*) 'LT=0.1' 
        write(9,*) 'EP=72' 
        size=(xmax-xmin)*.005 
        write(9,'(a,f10.2)') 'FC=BLACK T=Circle', size 
    end do 
     
    close(9) 
     
    cur_fld_name=cur_dem_name 
    len=IActualLength(cur_fld_name) 
    cur_fld_file=cur_fld_name(:len)//'.fld' 

end subroutine raster2fld2tecplot                                                   
!----------------------------------------------------------------------
subroutine raster2eprop 
    use gb 
	implicit none

	integer :: i, j, k, inopt, nearx, neary
	integer :: my_imenutwo
	real :: y1, y2, y3, y4, t, u

    logical foundx,foundy,interp 
    real(dr) xc,yc 
     
	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

    inopt=my_IMenuTwo('Interpolate','Nearest value',  & 
    'Assign how? ',1,1) 
    if(inopt.eq.1) then 
        interp=.true. 
    else 
        interp=.false. 
    endif 
     
     
    do i=1,ne 
        call find_centroid(i,xc,yc) 
         
        ! find x column
        j=0 
        foundx=.false. 
        do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
            j=j+1 
            if(xc.ge.demx(j) .and. xc.le.demx(j+1)) then 
                foundx=.true. 
            endif 
        end do 
         
        ! find y row
        k=0 
        foundy=.false. 
        do while ((k.lt.nydem-1) .and. (.not. foundy)) 
            k=k+1 
            if(yc.ge.demy(k) .and. yc.le.demy(k+1)) then 
                foundy=.true. 
            endif 
        end do 
         
        if(foundx .and. foundy) then 
            if(interp) then ! bi-linear interpolation
                y1=elev(j,k) 
                y2=elev(j+1,k) 
                y3=elev(j+1,k+1) 
                y4=elev(j,k+1) 
                t=(xc-demx(j))/(demx(j+1)-demx(j)) 
                u=(yc-demy(k))/(demy(k+1)-demy(k)) 
                eprop(i)=(1.0-t)*(1.0-u)*y1+  & 
                t*(1.0-u)*y2+t*u*y3+(1.0-t)*u*y4 
            else ! nearest neighbour
                if(abs(xc-demx(j)) < abs(xc-demx(j+1))) then 
                    nearx=j 
                else 
                    nearx=j+1 
                endif 
                if(abs(yc-demy(k)) < abs(yc-demy(k+1))) then 
                    neary=k 
                else 
                    neary=k+1 
                endif 
                eprop(i)=elev(nearx,neary) 
            endif 
        else ! assign missing value
            eprop(i)=vmiss 
        endif 
         
    end do 
     
    cur_nprp_name=cur_dem_name 

end subroutine raster2eprop                                                         
!----------------------------------------------------------------------
subroutine raster2nprop 
    use gb 
	implicit none

	integer :: i, j, k, inopt, nearx, neary
	integer :: my_imenutwo
	real(dr) :: y1, y2, y3, y4, t, u

    logical foundx,foundy,interp 
     
	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

    inopt=my_IMenuTwo('Interpolate','Nearest value',  & 
    'Assign how? ',1,1) 
    if(inopt.eq.1) then 
        interp=.true. 
    else 
        interp=.false. 
    endif 
     
     
    do i=1,nn 
        ! find x column
        j=0 
        foundx=.false. 
        do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
            j=j+1 
            if(x(i).ge.demx(j) .and. x(i).le.demx(j+1)) then 
                foundx=.true. 
            endif 
        end do 
         
        ! find y row
        k=0 
        foundy=.false. 
        do while ((k.lt.nydem-1) .and. (.not. foundy)) 
            k=k+1 
            if(y(i).ge.demy(k) .and. y(i).le.demy(k+1)) then 
                foundy=.true. 
            endif 
        end do 
         
        if(foundx .and. foundy) then 
            if(interp) then ! bi-linear interpolation
                y1=elev(j,k) 
                y2=elev(j+1,k) 
                y3=elev(j+1,k+1) 
                y4=elev(j,k+1) 
				if(y1 /= vmiss .and. y2 /= vmiss .and. &
				   y3 /= vmiss .and. y4 /= vmiss) then  ! no missing values, interpolate 
					t=(x(i)-demx(j))/(demx(j+1)-demx(j)) 
					u=(y(i)-demy(k))/(demy(k+1)-demy(k)) 
					nprop(i)=(1.0-t)*(1.0-u)*y1+  & 
					t*(1.0-u)*y2+t*u*y3+(1.0-t)*u*y4 
				endif
            else ! nearest neighbour
				if(y1 /= vmiss .and. y2 /= vmiss .and. &
				   y3 /= vmiss .and. y4 /= vmiss) then  ! no missing values, assign 
					if(abs(x(i)-demx(j)) < abs(x(i)-demx(j+1))) then 
						nearx=j 
					else 
						nearx=j+1 
					endif 
					if(abs(y(i)-demy(k)) < abs(y(i)-demy(k+1))) then 
						neary=k 
					else 
						neary=k+1 
					endif 
					nprop(i)=elev(nearx,neary) 
				endif
            endif 
        endif 
         
    end do 
     
    cur_nprp_name=cur_dem_name 

end subroutine raster2nprop                                                         
!----------------------------------------------------------------------
subroutine raster2eprop_ch
    use gb 
	implicit none

	integer :: i, j, k, inopt, nearx, neary
	integer :: my_imenutwo
	real :: y1, y2, y3, y4, t, u

    logical foundx,foundy,interp 
    real(dr) xc,yc 
     
	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

    inopt=my_IMenuTwo('Interpolate','Nearest value',  & 
    'Assign how? ',1,1) 
    if(inopt.eq.1) then 
        interp=.true. 
    else 
        interp=.false. 
    endif 
     
     
    do i=1,ne 
		if (.not. check(elem(i),chosen)) cycle 
		
		call find_centroid(i,xc,yc) 
         
        ! find x column
        j=0 
        foundx=.false. 
        do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
            j=j+1 
            if(xc.ge.demx(j) .and. xc.le.demx(j+1)) then 
                foundx=.true. 
            endif 
        end do 
         
        ! find y row
        k=0 
        foundy=.false. 
        do while ((k.lt.nydem-1) .and. (.not. foundy)) 
            k=k+1 
            if(yc.ge.demy(k) .and. yc.le.demy(k+1)) then 
                foundy=.true. 
            endif 
        end do 
         
        if(foundx .and. foundy) then 
            if(interp) then ! bi-linear interpolation
                y1=elev(j,k) 
                y2=elev(j+1,k) 
                y3=elev(j+1,k+1) 
                y4=elev(j,k+1) 
                t=(xc-demx(j))/(demx(j+1)-demx(j)) 
                u=(yc-demy(k))/(demy(k+1)-demy(k)) 
                eprop(i)=(1.0-t)*(1.0-u)*y1+  & 
                t*(1.0-u)*y2+t*u*y3+(1.0-t)*u*y4 
            else ! nearest neighbour
                if(abs(xc-demx(j)) < abs(xc-demx(j+1))) then 
                    nearx=j 
                else 
                    nearx=j+1 
                endif 
                if(abs(yc-demy(k)) < abs(yc-demy(k+1))) then 
                    neary=k 
                else 
                    neary=k+1 
                endif 
                eprop(i)=elev(nearx,neary) 
            endif 
        else ! assign missing value
            eprop(i)=vmiss 
        endif 
         
    end do 
     
    cur_nprp_name=cur_dem_name 

end subroutine raster2eprop_ch                                                         
!----------------------------------------------------------------------
subroutine raster2nprop_ch 
    use gb 
	implicit none

	integer :: i, j, k, inopt, nearx, neary
	integer :: my_imenutwo
	real :: y1, y2, y3, y4, t, u

    logical foundx,foundy,interp 
     
	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

    inopt=my_IMenuTwo('Interpolate','Nearest value',  & 
    'Assign how? ',1,1) 
    if(inopt.eq.1) then 
        interp=.true. 
    else 
        interp=.false. 
    endif 
     
     
    do i=1,nn 
		if (.not. check(node(i),chosen)) cycle 

        ! find x column
        j=0 
        foundx=.false. 
        do while ((j.lt.nxdem-1) .and. (.not. foundx)) 
            j=j+1 
            if(x(i).ge.demx(j) .and. x(i).le.demx(j+1)) then 
                foundx=.true. 
            endif 
        end do 
         
        ! find y row
        k=0 
        foundy=.false. 
        do while ((k.lt.nydem-1) .and. (.not. foundy)) 
            k=k+1 
            if(y(i).ge.demy(k) .and. y(i).le.demy(k+1)) then 
                foundy=.true. 
            endif 
        end do 
         
        if(foundx .and. foundy) then 
            if(interp) then ! bi-linear interpolation
                y1=elev(j,k) 
                y2=elev(j+1,k) 
                y3=elev(j+1,k+1) 
                y4=elev(j,k+1) 
                t=(x(i)-demx(j))/(demx(j+1)-demx(j)) 
                u=(y(i)-demy(k))/(demy(k+1)-demy(k)) 
                nprop(i)=(1.0-t)*(1.0-u)*y1+  & 
                t*(1.0-u)*y2+t*u*y3+(1.0-t)*u*y4 
            else ! nearest neighbour
                if(abs(x(i)-demx(j)) < abs(x(i)-demx(j+1))) then 
                    nearx=j 
                else 
                    nearx=j+1 
                endif 
                if(abs(y(i)-demy(k)) < abs(y(i)-demy(k+1))) then 
                    neary=k 
                else 
                    neary=k+1 
                endif 
                nprop(i)=elev(nearx,neary) 
            endif 
        else ! assign missing value
            nprop(i)=vmiss 
        endif 
         
    end do 
     
    cur_nprp_name=cur_dem_name 

end subroutine raster2nprop_ch                                                         
!----------------------------------------------------------------------
subroutine read_e00
    use gb 
	implicit none

	integer :: i, j, k, ndum
    integer :: ifil, nfil             
    character(80) :: file_list(maxfil) 

    character*80 line

	have_raster=.false.
	     
    nfil=maxfil 
    call IOsDirName(curdir) 
    call iosdirentrytype('fd') 
    call iosdirlist(curdir,'*.e00',file_list,nfil) !fred .fld assumed field data extension
    if(nfil <= 0) return
	 
    !       present a menu with the asc file names
	call scrl_menu(file_list,nfil,nwx,nwy,'Raster files ','dem.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
        cur_dem_file=file_list(ifil) 
         
        open(12,file=cur_dem_file,form='formatted') 
        read(12,'(a)') cur_dem_name 
        read(12,'(a)') line 
        read(12,*) nxdem,nydem,ndum,vmiss 
        if(allocated(demx)) deallocate(demx,demy,elev) 
        allocate(demx(nxdem),demy(nydem),elev(nxdem,nydem),stat=ialloc) 
        call check_alloc(ialloc,'Raster arrays') 
         
        read(12,*) xspc,yspc 
        read(12,*) dxmin,dymin 
        read(12,*) dxmax,dymax 
         
        demx(1)=dxmin 
        do i=2,nxdem 
            demx(i)=demx(i-1)+xspc 
        end do 
         
        demy(1)=dymin 
        do i=2,nydem 
            demy(i)=demy(i-1)+yspc 
        end do 
         
        !        read(12,'(5e14.7)') ((elev(j,k),j=1,nxdem),k=nydem,1,-1)
        read(12,*) ((elev(j,k),j=1,nxdem),k=nydem,1,-1) 
        call IWinClose(1) 
         
         
        close(12) 

		have_raster=.true.

	end select     

end subroutine read_e00                                                             
!----------------------------------------------------------------------
subroutine create_raster 
    use gb 
	implicit none

	integer :: j, k, ntim, ndum, len
	real :: d2, d3

    real time_begin,time_end 
     
	if(.not. have_raster) then
		call mess_wait('Pick raster to use as template.')
		call read_raster_header
	endif	 

	if(.not. have_raster) return

    if(ndata.le.0) call field_menu 

    if(ndata.le.0) return
     
    call krig_params 
    if(abort) return 
     
    call cpu_time(time_begin) 
     
    if(allocated(serr)) deallocate(serr) 
    allocate(serr(nxdem,nydem),stat=ialloc) 
    call check_alloc(ialloc,'Serr arrays') 
     
     
    call gb_message('Kriging raster point values...') 
    do j=1,nxdem 
        do k=1,nydem 
            !       if(elev(j,k).ne.vmiss) then
            call krig_point(demx(j),demy(k),elev(j,k),serr(j,k),d2,d3) 
            !          endif
	        call gb_progress(int(real(j)/real(nxdem)*100)) 
        end do 
    end do 

    call cpu_time(time_end) 
    ntim=nint(time_end-time_begin) 
    call IWinOutStringXY(1,1,'Time to Krig chosen nodes (seconds): ') 
    call IWinOutIntegerXY(40,1,ntim,10) 
    call key_pause 
     
	call gb_message_close
     
    ndum=2 
     
    len=iactuallength(cur_fld_file) 
    ofile=cur_fld_file(:len)//'.krige.asc' 
    call write_raster(elev) 
     
    ofile=cur_fld_file(:len)//'.krige_error.asc' 
    call write_raster(serr) 
     
    deallocate(serr) 

end subroutine create_raster                                                        
!----------------------------------------------------------------------
subroutine write_raster(array) 
    use gb 
	implicit none

	integer :: j, k 

    real(sr) :: array(nxdem,nydem) ! dem elevations

	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 
     
    open(98,file=ofile,status='unknown',form='formatted') 
    write(98,'(a,i10)') 'ncols ',nxdem 
    write(98,'(a,i10)') 'nrows ',nydem 
    write(98,'(a,e14.7)') 'xllcorner ',dxmin 
    write(98,'(a,e14.7)') 'yllcorner ',dymin 
    write(98,'(a,e14.7)') 'cellsize ',xspc 
    write(98,'(a,e14.7)') 'nodata_value ',vmiss 
    write(98,'(5(1x,e14.7))') ((array(j,k),j=1,nxdem),k=nydem,1,-1) 
    close(98) 
     
end subroutine write_raster 
!----------------------------------------------------------------------
subroutine show_raster 
    use gb 
	implicit none

	integer :: i, j

	if(.not. have_raster) then
		call mess_wait('Read or create a raster first.')
		return
	endif	 

	call IGrColourN(green) 
	call IGrFillPattern(0,0,0) 
     
    do i=1,nxdem-1 
        do j=1,nydem-1 
			if(elev(i,j) /= vmiss .and. elev(i,j+1) /= vmiss .and. &
			   elev(i+1,j) /= vmiss .and. elev(i+1,j+1) /= vmiss) then  ! plot this rectangle
			   	call IGrRectangle(sngl(demx(i)),sngl(demy(j)),sngl(demx(i+1)),sngl(demy(j+1))) 
			endif
        end do 
    end do 

end subroutine show_raster                                                         
