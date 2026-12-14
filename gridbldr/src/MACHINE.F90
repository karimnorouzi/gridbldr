module machine_constants
!
! Purpose: Define kind parameters for use with declaration statements
!  
!  e.g.     real(dr)    ::  var2
!           integer(di) ::  ivar2
!
! Revisions:
!    Date       Programmer        Description of change
!    --------   ------------      ---------------------  
!    06/04/00   R.G. McLaren      Original code
    implicit none
    
	integer, parameter :: dr=selected_real_kind(p=13,r=300)
    integer, parameter :: sr=selected_real_kind(p=6,r=30)
    integer, parameter :: di=selected_int_kind(9)

end module
