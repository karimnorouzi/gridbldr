!----------------------------------------------------------------------
subroutine rect_variable_gen 
    use gb 
    implicit none
     
    integer :: i, j, k, n1, n2, n3, n4

	do
		call read_xy_gridlines 
		if(abort) return 

		nn=0
		do  i=1,nx                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
			do  j=1,ny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       
				call new_node(nn,xi(i),yi(j)) 
			end do 
		end do 

		call plot_defaults

		!     generate element incidences
		ne=0 
		do  i=1,ny-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
			k=i 
			do  j=1,nx-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                     
				call add_element_no_plot(ne,k,k+ny,k+1,1) 
				call add_element_no_plot(ne,k+ny,k+ny+1,k+1,1) 
				k=k+ny 
			end do 
		end do 



		!     generate outer boundary node list
		number_y_first=.true.

		n1=1 
		n2=(nx-1)*ny+1 
		n3=nn 
		n4=ny 
		onbn=0 
		do  i=n1,n2-ny,ny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n2,n3-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n3,n4+ny,-ny                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              
			call new_obnd_node(onbn,i) 
		end do 
		do  i=n4,n1+1,-1                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                
			call new_obnd_node(onbn,i) 
		end do 

		obn(0)=n1+1 


		!     Make area 1 though may not be used
		call reallocate_boundary_arrays(1,onbn) 
		nbn(1)=onbn 
		do  j=0,onbn                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    
			bn(1,j)=obn(j) 
		end do 


		plan_view=.true. 

		area=1 
		call plot_defaults 
		call do_screen_plot
		
		if (.not. yesno(' Regenerate? ',1)) then 
			exit 
		endif 
	end do

	saved=.false. 
	have_grid=.true. 

end subroutine rect_variable_gen                                                  
!----------------------------------------------------------------------
subroutine read_xy_gridlines
	use gb
	implicit none


	integer :: i, nfil, ifil
    character(80) :: file_list(maxfil) 
    character(80) :: cur_file     
	character(80) :: line,keep 

	nfil=maxfil
	call IOsDirName(curdir)
	call iosdirentrytype('fd')
	call iosdirlist(curdir,'*.glines',file_list,nfil) !fred .glines assumed well coords extension

	if(nfil.le.0) then
		call range_error('File error','No grid line (.glines) files exist',' ')
		abort=.true.
		return
	endif
      
    ! present a menu with the well file names
	call scrl_menu(file_list,nfil,nwx,nwy,'Grid line ','gridline.rd',ifil) 

	select case (ifil)
    case (scr_menu_escape)  ! user escaped from menu
		return
	case default
		cur_file=file_list(ifil)

		open(98,file=cur_file,status='old',form='formatted')
		call message(' Reading file '//cur_file//'Please wait ')

		read(98,'(a)') line 
		write(keep,'(a)') line(4:) 
		read(keep,*) nx 
		call reallocate_cut_arrays(nx) 
		read(98,*) (xi(i),i=1,nx) 
		read(98,'(a)') line 
		write(keep,'(a)') line(4:) 
		read(keep,*) ny 
		call reallocate_cut_arrays(ny) 
		read(98,*) (yi(i),i=1,ny) 


		close(98)
		call IWinClose(1)

	end select

end subroutine read_xy_gridlines

!----------------------------------------------------------------------
subroutine find_ob_node(x1,y1,p_node) 
    use gb 
    implicit none

    integer :: i, p_node 
    real(dr) :: x1,y1 
	real :: dist_min, f1

    i=1 
    dist_min=1.0e20 
    do i=1,onbn 
        if(plan_view)then 
            f1=sqrt((x1-x(obn(i)))**2+((y1-y(obn(i))))**2) 
        else 
            f1=sqrt((x1-x(obn(i)))**2+((y1-y(obn(i)))*xy_ratio)**2) 
        endif 
        if(f1.lt.dist_min) then 
            p_node=obn(i) 
            dist_min=f1 
        endif 
    end do 

end subroutine find_ob_node                                                         
!----------------------------------------------------------------------
subroutine find_anyb_node(x1,y1,p_node) 
    use gb 
    implicit none

    integer :: i, j, p_node 
    real(dr) :: x1,y1 
	real :: dist_min, f1

    i=1 
    dist_min=1.0e20 
    do j=1,area 
        do i=1,nbn(j) 
            if(plan_view)then 
                f1=sqrt((x1-x(bn(j,i)))**2+((y1-y(bn(j,i))))**2) 
            else 
                f1=sqrt((x1-x(bn(j,i)))**2+((y1-y(bn(j,i)))*xy_ratio)**2) 
            endif 
            if(f1.lt.dist_min) then 
                p_node=bn(j,i) 
                dist_min=f1 
            endif 
        end do 
    end do 

end subroutine find_anyb_node                                                       
!----------------------------------------------------------------------
subroutine pt2pt_distance 
    use gb 
    implicit none

    logical :: right 
    real(dr) :: bxr(2),byr(2) 
	real :: dist

    do
		call mouse_show_read(bxr(1),byr(1),right,'pt2pt.mse') 
		if(right) return 
     
     
		call IWinOpen(itoolx,itooly,20,2) 
		call rubber_line(bxr(1),byr(1),bxr(2),byr(2),right,'pt2pt.mse') 
		if(right) then 
			call IGrPlotMode('N') 
			call IWinClose(1) 
			return
		else 
			! Plot result from rubber line
			call IGrPlotMode('E') 
			call IGrMoveTo(sngl(bxr(1)),sngl(byr(1))) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(bxr(2)),sngl(byr(2))) 
         
			dist=sqrt((bxr(1)-bxr(2))**2 + (byr(1)-byr(2))**2) 
			call IWinOutStringXY(1,1,'Distance:           ') 
			call IWinOutRealXY(1,2,dist,frmt(nfrmt_gen)) 
			CALL key_pause 
         
			! Clear the quadlines from the screen
			call IGrMoveTo(sngl(bxr(1)),sngl(byr(1))) 
			call IMouseCursorHide 
			call IGrLineTo(sngl(bxr(2)),sngl(byr(2))) 
			call IWinClose(1) 
		endif 
	end do

end subroutine pt2pt_distance                                                       
