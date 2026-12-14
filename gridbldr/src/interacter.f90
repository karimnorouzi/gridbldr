module my_interacter
	! Purpose: Provide interface to Interacter subroutiens
	!
	! Revisions:
	!   Date      Programmer       Description of change
	!   ----      ----------       ---------------------
	! 03/04/00    R.G. McLaren     Original code
	!
	use interacter
	implicit none

	integer, parameter :: help=22
	integer, parameter :: escape=23
	integer, parameter :: tools_menu=28
	integer, parameter :: rmouse=-2

	! inkeyevent key_codes  
	integer, parameter :: f1_key=171
	integer, parameter :: left_mouse_down=251
	integer, parameter :: middle_mouse_down=252
	integer, parameter :: right_mouse_down=253
	integer, parameter :: left_mouse_up=254
	integer, parameter :: mouse_move=257

	integer, parameter :: scr_menu_escape=1000


	contains

	subroutine vmenu(menu_list,nopt,col,row,menu_title,helpfile,iopt)
		! Purpose: provide interface to Interacter vertical menu

		implicit none
		! Calling arguments:  
		character(len=*), intent(inout) :: menu_list(:)  ! string of choices
		character(len=*), intent(in) :: menu_title	! tiel of menu
		character(len=*), intent(in) :: helpfile	! name of help file
		integer :: nopt		! number of choices
		integer :: col		! menu at column 
		integer :: row		! menu at row	
		integer :: iopt       ! user's choice 

		! Local variables:
		integer :: exit_key	! key user pressed 							

		call init_menu  ! set menu style and behaviour
		
		do
			iopt=IMenuVertic(menu_list,nopt,col,row,menu_title,0,2,iopt)
			exit_key=InfoInput(55)
			
			select case (exit_key)
			case (escape) 
				iopt=99
				return
			case (help) 
				call do_help(helpfile)
			case (tools_menu, rmouse)
				call general_menu
				iopt=1
			case default
				return       
			endselect
		end do 

	end subroutine
	!-------------------------------------------------------------------------------------------------
	subroutine vmenu_general(menu_list,nopt,col,row,menu_title,helpfile,iopt)
		! Purpose: provide special interface to Interacter vertical menu for the general (or tools) menu 

		implicit none
		! Calling arguments:  
		character(len=*), intent(inout) :: menu_list(:)  ! string of choices
		character(len=*), intent(in) :: menu_title	! tiel of menu
		character(len=*), intent(in) :: helpfile	! name of help file
		integer :: nopt		! number of choices
		integer :: col		! menu at column 
		integer :: row		! menu at row	
		integer :: iopt       ! user's choice 

		! Local variables:
		integer :: exit_key	! key user pressed 							

		call init_menu  ! set menu style and behaviour
		menu: do
			iopt=IMenuVertic(menu_list,nopt,col,row,menu_title,0,2,iopt)
			exit_key=InfoInput(55)
			
			select case (exit_key)
			case (escape) 
				iopt=99
				return
			case (help) 
				call do_help(helpfile)
			case (tools_menu, rmouse)
				! do nothing
				iopt=99
				return
			case default
				return      
			endselect
			
		end do menu

	end subroutine
	!-------------------------------------------------------------------------------------------------
	subroutine scrl_menu(menu_list,nopt,col,row,menu_title,helpfile,iopt)
		! Purpose: provide interface to Interacter scrolling menu

		implicit none
		! Calling arguments:  
		character(len=*), intent(inout) :: menu_list(:)  ! string of choices
		character(len=*), intent(in) :: menu_title	! title of menu
		character(len=*), intent(in) :: helpfile	! name of help file
		integer :: nopt		! number of choices
		integer :: col		! menu at column 
		integer :: row		! menu at row	
		integer :: iopt       ! user's choice 

		! Local variables:
		integer :: exit_key	! key user pressed 							

		call init_menu  ! set menu style and behaviour
		menu: do
			iopt=IMenuScroll(menu_list,nopt,col,row,menu_title,20,2,iopt)
			exit_key=InfoInput(55)
			if(exit_key==escape) then
				iopt=scr_menu_escape
				exit menu
			else if(exit_key==help) then
				call do_help(helpfile)
			else if(exit_key.eq.tools_menu .or. exit_key.eq.rmouse) then
				call general_menu
			else   ! valid pick
				exit        
			endif

		end do menu

	end subroutine scrl_menu
	!-------------------------------------------------------------------------------------------------
	subroutine init_menu
		! Purpose: Initialize Interacter menu call
		!
		! Revisions:
		!   Date      Programmer       Description of change
		!   ----      ----------       ---------------------
		! 03/04/00    R.G. McLaren     Original code
		!
		implicit none
		call ineventselect(0,1+8)  ! enable mouse button down + movement events
		call ITextColour('Black','White')
		call InHighlight('BWhite','Blue')
		! 3D Frame for window
		call IFrameType(9)        ! 3D window
		call IFrameOptions(6,15)  ! White primary border colour
		call IFrameOptions(7,8)   ! Black secondary border colour
		call InControlKey(29,0)   ! disable spare highlight movement control keys
		call InControlKey(30,0)   ! disable spare highlight movement control keys


		call inmouseoptions(2,1) ! Enable exit by mouse click outside field
		call InFlush
		call InPopup('ON')
	end subroutine init_menu
	!-------------------------------------------------------------------------------------------------

end module my_interacter