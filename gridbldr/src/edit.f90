!----------------------------------------------------------------------
subroutine edit_menu 
    use gb 
	implicit none

	integer :: iopt
	character(12) :: option_list(10)
	option_list=(/	'Mesh', &
					'Node',  & 
					'Element',  & 
					'Segments',  & 
					'Boundary',  & 
					'Field data',  & 
					'Overlays',  & 
					'Raster', &
					!     &    'Rivers',  &
					'Hydrographs',  & 
					'Wells' &
				 /) 

	iopt=1
	do
		call vmenu(option_list,10,nwx,nwy,'Edit','edit.mnu',iopt) !fred help file out of date
		select case(iopt)
		case (99)  ! user escaped from menu
			exit
		case (1) 
			call mesh_menu 
		case (2)
			call node_menu 
		case (3) 
			call element_menu 
		case (4) 
			call segments_menu 
		case (5) 
			call boundary_menu 
		case (6) 
			call field_menu 
		case (7 ) ! fred .and. nnovr.gt.0)
			call overlay_menu 
		case (8) 
			call raster_menu 
		case (9) 
			!		call rivers_menu
			!      case (9)
			call hydrograph_menu 
		case (10) 
			call wells_menu 
		endselect 
    end do 

end subroutine edit_menu                                                            
