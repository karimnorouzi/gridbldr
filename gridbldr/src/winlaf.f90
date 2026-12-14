!----------------------------------------------------------------------
subroutine main_menu 
    use gb 
	implicit none 

    integer :: iopt 
    character(9) :: option_list(6) 
    option_list=(/	'File',  & 
					'Generate',  & 
					'Edit',  & 
					'Check',  & 
					'Help',  & 
					'Quit'  & 
			     /) 
     
    call initialize_arrays 
     
    iopt=1 
    do 
        call vmenu(option_list,6,nwx,nwy,'Main Menu','main.mnu',iopt) !fred help file out of date
        select case(iopt) 
        case (99) ! user escaped from menu
            if(yesno(' Are you sure you want to quit? ',2)) then 
                if(have_grid .and. .not. saved) then 
                    call check_save 
                endif 
                exit 
            endif 
        case (1) 
            call file_menu 
        case (2) 
            if(have_grid)then 
                call check_save 
                call set_up_local 
                have_grid=.false. 
                call IMouseCursorHide 
                call IGrAreaClear 
                call gb_exit 
                call initialize_arrays 
            endif 
            call generate_menu 
            if(have_grid) then 
                call init_chosen 
                call set_bnode_types 
                call check_save 
            endif 
            do_gendat=.false. 
        case (3) 
            if (have_grid) call edit_menu 
        case (4) 
            call check_menu 
        case (5) 
            call do_help('general.h') 
        case (6) 
            if(yesno(' Are you sure you want to quit? ',2)) then 
                if(have_grid .and. .not. saved) then 
                    call check_save 
                endif 
                exit 
            endif 
        end select 
    end do 
     
end subroutine main_menu                                                            
!----------------------------------------------------------------------
subroutine check_menu 
    use gb 
	implicit none 

    integer :: iopt 
    character(18) :: option_list(4) 
    option_list=(/	'Closest nodes',  & 
					'Zero area elements',  & 
					'4 node connections',  & 
					'Relax grid'  & 
				 /) 
     
    ofile=cur_prefix(:flen)//'.chk' 
    open(98,file=ofile,status='unknown') 
     
    iopt=1 
    do 
        call vmenu(option_list,4,nwx,nwy,'Check','check.mnu',iopt) !fred help file out of date
        select case(iopt) 
        case (99) ! user escaped from menu
			exit 
        case (1) 
	        call check_closest_node 
		case (2) 
			call check_el_area 
		case (3) 
			call remove_n4conn 
		case (4) 
			call relax_grid 
			call do_screen_plot 
		end select
	end do	 

    close(98) 

end subroutine check_menu                                                           
!----------------------------------------------------------------------
subroutine generate_menu 
    use gb 
	implicit none 

    integer :: iopt 
    character(11) :: option_list(4) 
    option_list=(/	'Irregular', &
					'Rectangular', &
					'Wedge', &
					'Layered' &
				 /) 

    iopt=1 
    do 
        call vmenu(option_list,4,nwx,nwy,'Generate','generate.mnu',iopt) !fred help file out of date
        select case(iopt) 
        case (99) ! user escaped from menu
			exit
        case (1) 
			do_gendat=.true. 
			call gen_irr_menu 
			if(abort) cycle 
			exit
		case (2) 
			call gen_rect_menu 
			if(abort) cycle
			structured_numbering=.true.
			paired_elements=.true.
			exit
		case (3) 
			do_gendat=.false. 
			call wedge_gen 
			if(abort) cycle
			structured_numbering=.true.
			paired_elements=.true.
			exit
		case (4) 
			do_gendat=.false. 
			call layer_gen 
			if(abort) cycle 
			structured_numbering=.true.
			paired_elements=.true.
			exit
		end select
	end do

    if(have_grid) call raw_grid 

end subroutine generate_menu                                                        
!----------------------------------------------------------------------
subroutine gen_irr_menu 
    use gb 
	implicit none 

    integer :: iopt
    character(14) :: option_list(3) 
    option_list=(/	'Plan-view', &
					'Cross-section', &
					'Import' &
				 /)

    iopt=1 
    do 
        call vmenu(option_list,3,nwx,nwy,'Irregular','irrewgula.mnu',iopt) !fred help file out of date
        select case(iopt) 
        case (99) ! user escaped from menu
			exit
        case (1) 
			call plan_view_gen 
			if(abort) cycle
			exit
		case (2) 
			call cross_gen 
			if(abort) cycle 
			exit
		case (3) 
			call gen_irr_import_menu 
			if(abort) cycle
			exit
		end select
	end do

end subroutine gen_irr_menu                                                         
!----------------------------------------------------------------------
subroutine menu_laf 
	implicit none 
   
    call ITextColour('Black','White') 
    call InHighlight('BWhite','Blue') 
     
    !     3D Frame for window
    call IFrameType(9) ! 3D window
    call IFrameOptions(6,15) ! White primary border colour
    call IFrameOptions(7,8) ! Black secondary border colour
     
    !     disable spare highlight movement control keys
    call InControlKey(29,0) 
    call InControlKey(30,0) 
     
    !     Enable exit by mouse click outside field
    call inmouseoptions(2,1) 
     
    call InFlush 

end subroutine menu_laf                                                             
!----------------------------------------------------------------------
subroutine form_laf 
	implicit none 

     
    call ITextColour('Black','White') 
    call InHighlight('BWhite','Blue') 
     
    !     3D Frame for window
    call IFrameType(9) ! 3D window
    call IFrameOptions(6,15) ! White primary border colour
    call IFrameOptions(7,8) ! Black secondary border colour
     
    !     define spare highlight movement control keys as cursor up/down
    call InControlKey(29,129) 
    call InControlKey(30,128) 
     
    !     Disable exit by mouse click outside field
    call inmouseoptions(2,0) 
     
end subroutine form_laf                                                             
!----------------------------------------------------------------------
subroutine yesno_laf 
	implicit none 

    call InPopup('ON') 
    call ITextColour('Black','White') 
    call InHighlight('BWhite','Blue') 
     
    !     3D Frame for window
    call IFrameType(9) ! 3D window
    call IFrameOptions(6,15) ! White primary border colour
    call IFrameOptions(7,8) ! Black secondary border colour
     
    call ICursor('off') 
    call InFlush 
     
end subroutine yesno_laf                                                            
!----------------------------------------------------------------------
subroutine mess_laf 
	implicit none 

    call ICursor('off') 
    call ITextColour('Black','White') 
    call IFrameType(9) ! 3D window
    call IFrameOptions(6,15) ! White primary border colour
    call IFrameOptions(7,8) ! Black secondary border colour
    call InFlush 
     
end subroutine mess_laf                                                             
!----------------------------------------------------------------------
subroutine key_pause 
	implicit none 

	integer :: ichr

    call ineventselect(0,1) 
    call InKeyEvent(ichr) 
    call ineventselect(0,1+8) 
     
end subroutine key_pause                                                            
